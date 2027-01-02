package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.io.IOException;
import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.OptionalDouble;

/**
 * A model whose sampler does more than the trees, as R's {@code bartMachine()} with {@code linear_covariates}, {@code random_intercepts},
 * {@code censored} or {@code y_upper}, {@code heteroskedastic}, {@code nonparametric_errors}, or an ordered factor of three or more levels as the response: see
 * {@link ExtendedOptions}. It can be used by several threads at once; {@link #close()} frees its memory, as for {@link BartModel}.
 *
 * <p>Results are {@link Results}, named arrays that are listed in {@code bindings/c/bart.h} at {@code bart_extended_predict()} and the functions after
 * it. The model is saved as version 3 of the model file, which R reads.
 */
public final class ExtendedModel implements SavedModel {
    final ModelHandle handle;
    private final ModelKind kind;
    private final boolean classification;
    private final boolean censored;
    private final boolean heteroskedastic;
    private final boolean logResponse;
    private final double quantile;
    private final boolean nonparametricErrors;
    private final int numDraws;
    private final List<String> labels;
    private final List<String> linearCovariates;
    private final String randomIntercepts;
    private final List<String> groups;

    /** Takes over the engine's model. */
    ExtendedModel(MemorySegment model) {
        handle = new ModelHandle(model, Native.EXTENDED_FREE);
        kind = ModelKind.of(Native.get(() -> (int) Native.EXTENDED_KIND.invokeExact(model)));
        classification = Native.get(() -> (int) Native.EXTENDED_IS_CLASSIFICATION.invokeExact(model)) != 0;
        censored = Native.get(() -> (int) Native.EXTENDED_IS_CENSORED.invokeExact(model)) != 0;
        heteroskedastic = Native.get(() -> (int) Native.EXTENDED_IS_HETEROSKEDASTIC.invokeExact(model)) != 0;
        logResponse = Native.get(() -> (int) Native.EXTENDED_IS_LOG_RESPONSE.invokeExact(model)) != 0;
        quantile = Native.get(() -> (double) Native.EXTENDED_QUANTILE.invokeExact(model));
        nonparametricErrors = Native.get(() -> (int) Native.EXTENDED_HAS_NONPARAMETRIC_ERRORS.invokeExact(model)) != 0;
        numDraws = Native.get(() -> (int) Native.EXTENDED_NUM_SAMPLES.invokeExact(model));
        labels = texts(Native.get(() -> (int) Native.EXTENDED_NUM_LABELS.invokeExact(model)),
                i -> Native.get(() -> Native.string((MemorySegment) Native.EXTENDED_LABEL.invokeExact(model, i))));
        linearCovariates = texts(Native.get(() -> (int) Native.EXTENDED_NUM_LINEAR_COVARIATES.invokeExact(model)),
                i -> Native.get(() -> Native.string((MemorySegment) Native.EXTENDED_LINEAR_COVARIATE.invokeExact(model, i))));
        randomIntercepts = Native.get(() -> Native.string((MemorySegment) Native.EXTENDED_RANDOM_INTERCEPTS.invokeExact(model)));
        groups = texts(Native.get(() -> (int) Native.EXTENDED_NUM_GROUPS.invokeExact(model)),
                i -> Native.get(() -> Native.string((MemorySegment) Native.EXTENDED_GROUP.invokeExact(model, i))));
    }

    static List<String> texts(int count, java.util.function.IntFunction<String> text) {
        return java.util.stream.IntStream.range(0, count).mapToObj(text).toList();
    }

    /** {@link Bart#bartMachineExtended}. */
    static ExtendedModel fit(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions, RunOptions run) {
        return new ExtendedModel(fitOrStart(data, response, options, extendedOptions, run, false)).illustrated(run);
    }

    /** {@link Bart#bartMachineExtendedNoWait}. */
    static BartMachineBuild<ExtendedModel> start(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions, RunOptions run) {
        run.refuseProgress();
        return building(fitOrStart(data, response, options, extendedOptions, run, true), run);
    }

    private static BartMachineBuild<ExtendedModel> building(MemorySegment build, RunOptions run) {
        return new BartMachineBuild<>(build, run.verbose(), done -> new ExtendedModel(BartModel.modelOf(done, Native.BUILD_EXTENDED)).illustrated(run));
    }

    /** The engine's model or, with start, its build. */
    private static MemorySegment fitOrStart(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions, RunOptions run, boolean start) {
        MemorySegment[] made = new MemorySegment[1];
        Bart.call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment e = extendedOptions.forCall(response.isClassification() ? null : response.values(), data.rows(), arena);
            MemorySegment names = MemorySegment.NULL;
            if (response.isClassification()) {
                names = labelNames(List.of(response.classLabels().positive(), response.classLabels().negative()), arena);
            }
            MemorySegment given = names;
            printFitMessages(table, o, e, 0, response.isClassification() ? response.classLabels().positive() : null, run, arena);
            MemorySegment out = arena.allocate(ADDRESS);
            if (start) {
                Native.call(() -> (int) Native.FIT_EXTENDED_START.invokeExact(table, y, given, o, e, run.numThreads(), out));
            } else {
                Native.call(() -> (int) Native.FIT_EXTENDED.invokeExact(table, y, given, o, e, run.numThreads(), stub, MemorySegment.NULL, out), progress);
            }
            made[0] = out.get(ADDRESS, 0);
        });
        return made[0];
    }

    /** Whether heteroskedastic models are tried, which the cross-validation of {@link BartModel} does; an error if a plain model could be chosen. */
    private static boolean choosesNoise(Response response, BartOptions options, CvOptions cvOptions, String instead) {
        if (!cvOptions.triesHeteroskedastic() || response.isClassification()) {
            return false;
        }
        if (options.responseTransform() != BartOptions.ResponseTransform.LOG && !cvOptions.onlyHeteroskedastic()) {
            throw new IllegalArgumentException("the best model may be a plain one: " + instead);
        }
        return true;
    }

    /** {@link Bart#bartMachineExtendedCVNoWait}. */
    static BartMachineBuild<CvFit<ExtendedModel>> startCv(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        if (choosesNoise(response, options, cvOptions, "use Bart.bartMachineCVNoWait()")) {
            return BartModel.startCv(data, response, options, cvOptions, run, CvFit::ofExtended);
        }
        run.refuseProgress();
        MemorySegment[] made = new MemorySegment[1];
        Bart.call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment cv = cvOptions.forCall(data.rows(), arena);
            made[0] = BartMachineBuild.start(arena, out -> (int) Native.FIT_EXTENDED_CV_START.invokeExact(table, y, o, cv, run.numThreads(), out));
        });
        return crossValidating(made[0], run);
    }

    private static BartMachineBuild<CvFit<ExtendedModel>> crossValidating(MemorySegment build, RunOptions run) {
        BartMachineBuild.printCrossValidates(run);
        return new BartMachineBuild<>(build, run.verbose(), done -> {
            Results stats = BartMachineBuild.stats(done);
            return CvFit.of(new ExtendedModel(BartModel.modelOf(done, Native.BUILD_EXTENDED)).illustrated(run), stats);
        });
    }

    /** {@link Bart#bartMachineCVNoWait} of an ordinal response. */
    static BartMachineBuild<CvFit<ExtendedModel>> startOrdinalCv(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            CvOptions cvOptions, RunOptions run) {
        run.refuseProgress();
        return crossValidating(OrdinalFits.call(data, response, labels, options, extendedOptions, run, g -> {
            MemorySegment cv = cvOptions.forOrdinalCall(data.rows(), g.arena());
            return BartMachineBuild.start(g.arena(), out -> (int) Native.FIT_ORDINAL_CV_START.invokeExact(g.table(), g.level(), g.labels(), g.numLabels(), g.options(),
                    g.extendedOptions(), cv, run.numThreads(), out));
        }), run);
    }

    /** {@link Bart#bartMachineExtendedCV}. */
    static CvFit<ExtendedModel> fitCv(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        if (choosesNoise(response, options, cvOptions, "use Bart.bartMachineCV() or Bart.bartMachineClassesCV()")) {
            return BartModel.fitCv(data, response, options, cvOptions, run).ofExtended();
        }
        List<CvFit<ExtendedModel>> result = new ArrayList<>();
        Bart.call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment cv = cvOptions.forCall(data.rows(), arena);
            if (run.verbose()) {
                Native.message((buffer, size) -> (int) Native.CV_MESSAGES.invokeExact(o, cv, MemorySegment.NULL, buffer, size));
            }
            MemorySegment out = arena.allocate(ADDRESS);
            MemorySegment stats = arena.allocate(ADDRESS);
            Native.call(() -> (int) Native.FIT_EXTENDED_CV.invokeExact(table, y, o, cv, run.numThreads(), stub, MemorySegment.NULL, out, stats), progress);
            MemorySegment found = stats.get(ADDRESS, 0);
            ExtendedModel model;
            Results copied;
            try {
                model = new ExtendedModel(out.get(ADDRESS, 0));
                if (run.verbose()) {
                    Native.message((buffer, size) -> (int) Native.CV_MESSAGES.invokeExact(o, cv, found, buffer, size));
                }
            } finally {
                copied = Results.take(found);
            }
            CvFit<ExtendedModel> fit = CvFit.of(model, copied);
            if (run.verbose()) { // R's order: the settings, the chosen one, the messages of its model
                BartOptions.setBest(o, fit.cvStats(), true);
                Native.message((buffer, size) -> (int) Native.FIT_MESSAGES.invokeExact(table, o, MemorySegment.NULL, 0, buffer, size));
            }
            model.illustrated(run);
            result.add(fit);
        });
        return result.get(0);
    }

    /** {@link Bart#bartMachineOrdinal}. */
    static ExtendedModel fitOrdinal(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            RunOptions run) {
        return OrdinalFits.call(data, response, labels, options, extendedOptions, run, g -> {
            printFitMessages(g.table(), g.options(), g.extendedOptions(), 1, null, run, g.arena());
            MemorySegment out = g.arena().allocate(ADDRESS);
            Native.call(() -> (int) Native.FIT_ORDINAL.invokeExact(g.table(), g.level(), g.labels(), g.numLabels(), g.options(), g.extendedOptions(), run.numThreads(),
                    g.stub(), MemorySegment.NULL, out), g.progress());
            return new ExtendedModel(out.get(ADDRESS, 0));
        }).illustrated(run);
    }

    /** {@link Bart#bartMachineOrdinalNoWait}. */
    static BartMachineBuild<ExtendedModel> startOrdinal(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            RunOptions run) {
        run.refuseProgress();
        return building(OrdinalFits.call(data, response, labels, options, extendedOptions, run, g -> {
            printFitMessages(g.table(), g.options(), g.extendedOptions(), 1, null, run, g.arena());
            MemorySegment out = g.arena().allocate(ADDRESS);
            Native.call(() -> (int) Native.FIT_ORDINAL_START.invokeExact(g.table(), g.level(), g.labels(), g.numLabels(), g.options(), g.extendedOptions(),
                    run.numThreads(), out));
            return out.get(ADDRESS, 0);
        }), run);
    }

    /** Draws the trees to files, if {@code run} asks for it. */
    ExtendedModel illustrated(RunOptions run) {
        if (run.printTreeIllustrations()) {
            try (BartModel trees = trees()) {
                trees.printTreeIllustrations(run, this);
            }
        }
        return this;
    }

    static void printFitMessages(MemorySegment table, MemorySegment options, MemorySegment extendedOptions, int ordinal, String target,
            RunOptions run, Arena arena) {
        if (run.verbose()) {
            MemorySegment level = target == null ? MemorySegment.NULL : arena.allocateFrom(target);
            Native.message((buffer, size) ->
                    (int) Native.EXTENDED_FIT_MESSAGES.invokeExact(table, options, extendedOptions, ordinal, level, 0, buffer, size));
        }
    }

    static MemorySegment labelNames(List<String> labels, Arena arena) {
        MemorySegment names = arena.allocate(ADDRESS, Math.max(1, labels.size()));
        for (int i = 0; i < labels.size(); i++) {
            names.setAtIndex(ADDRESS, i, arena.allocateFrom(labels.get(i)));
        }
        return names;
    }

    /**
     * Reads a model from the bytes that {@link #toBytes()} gives.
     *
     * @param bytes the content of a model file
     * @return the model
     */
    public static ExtendedModel fromBytes(byte[] bytes) {
        return new ExtendedModel(ModelHandle.deserialize(bytes, Native.EXTENDED_DESERIALIZE));
    }

    /**
     * Saves the model (version 3 of the model file), which the packages of every language and R read. The training data are not kept.
     *
     * @param file the file
     * @throws IOException if the file cannot be written
     */
    @Override
    public void bartMachineSave(Path file) throws IOException {
        Files.write(file, toBytes());
    }

    /**
     * The content of the file that {@link #bartMachineSave(Path)} writes.
     *
     * @return the bytes
     */
    @Override
    public byte[] toBytes() {
        return handle.serialize(Native.EXTENDED_SERIALIZE);
    }

    /**
     * Which kind of model it is, the first that applies of a log response, ordinal, with nonparametric errors, heteroskedastic, with random intercepts, with a linear part, censored.
     *
     * @return the kind
     */
    @Override
    public ModelKind kind() {
        return kind;
    }

    /**
     * Whether the model is one of two classes.
     *
     * @return false for regression and ordinal models
     */
    public boolean isClassification() {
        return classification;
    }

    /**
     * Whether responses were censored.
     *
     * @return yes or no
     */
    public boolean isCensored() {
        return censored;
    }

    /**
     * Whether the standard deviation of the noise depends on the predictors.
     *
     * @return yes or no
     */
    public boolean isHeteroskedastic() {
        return heteroskedastic;
    }

    /**
     * Whether it is a model of log(y) ({@link BartOptions.ResponseTransform#LOG}): {@code mean}, {@code lower}, {@code upper}, {@code draws} and the prediction interval
     * of {@link #predict} are on the scale of y; the standard deviation of the noise, the linear part, {@link #trees()}, {@link #summary()}, {@link #fitResults()} and the
     * check of normality on that of log(y).
     *
     * @return yes or no
     */
    public boolean isLogResponse() {
        return logResponse;
    }

    /**
     * The quantile of the response that the model is of ({@link BartOptions#quantile()}). {@code mean}, {@code lower}, {@code upper} and {@code draws} of {@link #predict} are then of
     * it, and the sigma^2 of {@link #trees()} is the variance of the working (asymmetric Laplace) errors, not that of the noise. There is no prediction interval: for one that
     * contains a new response with probability 0.9, build two models, of the quantiles 0.05 and 0.95, and take the predictions of both.
     *
     * @return its probability; empty for the other models
     */
    public OptionalDouble quantile() {
        return Double.isNaN(quantile) ? OptionalDouble.empty() : OptionalDouble.of(quantile);
    }

    /**
     * Whether the errors are a Dirichlet-process mixture of normals ({@link BartOptions.Builder#nonparametricErrors}). {@code mean} of {@link #predict} is then E(y | x), in
     * every draw f(x) plus the mean of the errors; the prediction intervals are quantiles of the mixture; and the variance of the errors is where sigma^2 is for normal
     * errors.
     *
     * @return yes or no
     */
    public boolean hasNonparametricErrors() {
        return nonparametricErrors;
    }

    /**
     * The number of posterior draws.
     *
     * @return the number of draws
     */
    public int numDraws() {
        return numDraws;
    }

    /**
     * The labels of an ordinal model from the lowest, or of two classes, that whose probability is predicted first.
     *
     * @return the labels; none for regression
     */
    public List<String> labels() {
        return labels;
    }

    /**
     * The covariates that enter linearly.
     *
     * @return their names, in the order of the columns of {@code beta} of {@link #getLinearPart()}
     */
    public List<String> linearCovariates() {
        return linearCovariates;
    }

    /**
     * The column whose levels have random intercepts.
     *
     * @return its name, or null
     */
    public String randomIntercepts() {
        return randomIntercepts;
    }

    /**
     * The groups of the random intercepts.
     *
     * @return the levels, in the order of the columns of {@code random_intercepts} of {@link #getLinearPart()}
     */
    public List<String> groups() {
        return groups;
    }

    /**
     * Predictions at rows of data. A group that the training data did not have has the intercept 0 and the variance of the intercepts as further noise.
     *
     * @param data new data with every column of the training data
     * @param confLevel the probability of the intervals, such as 0.95
     * @param keepDraws whether to return the draws too
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return {@code mean} (the response, the probability of the positive class, or the latent mean of an ordinal model), {@code lower} and {@code upper}
     *     (its credible interval); regression: {@code y_hat} (the prediction, here the mean) and, of a model of log(y), {@code unreliable_means} (one number: of how many rows a few
     *     extreme draws rule the mean, which can then be far too large; take the median for such a model), {@code prediction_lower}, {@code prediction_upper} (the interval of a new response) and {@code sd_mean} (the
     *     standard deviation of the noise), but not of a {@link #quantile()}; ordinal: {@code class_probs} (rows x labels) and {@code class} (the place of the most probable label in
     *     {@link #labels()}, from 0). With {@code keepDraws} also {@code draws} (rows x draws), {@code sd_draws}, {@code class_draws} (rows x (draws *
     *     labels), label after label)
     */
    public Results predict(DataTable data, double confLevel, boolean keepDraws, RunOptions run) {
        return predict(data, confLevel, keepDraws, SummarizePosteriorVia.MEAN, run);
    }

    /**
     * The same, where the prediction {@code y_hat} of a regression is the mean, the median or the mode of the posterior draws (R's {@code summarize_posterior_via}). Classification and ordinal
     * models take only the mean.
     *
     * @param data new data with every column of the training data
     * @param confLevel the probability of the intervals, such as 0.95
     * @param keepDraws whether to return the draws too
     * @param summarizePosteriorVia what {@code y_hat} is of the draws
     * @param run the number of threads and whether R's warnings are printed ({@link RunOptions#withVerbose}): about new columns and levels, and, of a model of log(y), about means that a
     *     few extreme draws rule
     * @return as {@link #predict(DataTable, double, boolean, RunOptions)}; {@code unreliable_means} only with the mean
     */
    public Results predict(DataTable data, double confLevel, boolean keepDraws, SummarizePosteriorVia summarizePosteriorVia, RunOptions run) {
        handle.warnOfNewData(data, run, Native.EXTENDED_NEW_DATA_WARNING);
        int keep = keepDraws ? 1 : 0;
        int via = summarizePosteriorVia.ordinal();
        Results results = handle.results(data, (model, table, out, arena) ->
                (int) Native.EXTENDED_PREDICT_VIA.invokeExact(model, table, confLevel, keep, via, run.numThreads(), out));
        Bart.warnOfUnreliableMeans(results, data.rows(), run);
        return results;
    }

    /**
     * R's {@code bart_predict_for_test_data()} of a model of a {@link #quantile()}: the predictions for data whose response is known, and their errors. Those of the other models
     * are in {@link #summaryValues(HeldOutData)}.
     *
     * @param newData new data
     * @param newY the responses, one per row
     * @return the predicted quantiles and their errors
     */
    public QuantileTestPredictions bartPredictForTestData(DataTable newData, double[] newY) {
        return bartPredictForTestData(newData, newY, RunOptions.defaults());
    }

    /**
     * {@link #bartPredictForTestData(DataTable, double[])} with a number of threads.
     *
     * @param newData new data
     * @param newY the responses, one per row
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the predicted quantiles and their errors
     */
    public QuantileTestPredictions bartPredictForTestData(DataTable newData, double[] newY, RunOptions run) {
        return bartPredictForTestData(newData, newY, SummarizePosteriorVia.MEAN, run);
    }

    /**
     * The same with the mean, the median or the mode of the posterior draws of the quantile as the predictions. The errors are those of these predictions.
     *
     * @param newData new data
     * @param newY the responses, one per row
     * @param summarizePosteriorVia what the predictions are of the draws
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the predicted quantiles and their errors
     */
    public QuantileTestPredictions bartPredictForTestData(DataTable newData, double[] newY, SummarizePosteriorVia summarizePosteriorVia, RunOptions run) {
        if (Double.isNaN(quantile)) {
            throw new IllegalStateException("bartPredictForTestData is for quantile models here: summaryValues with HeldOutData has the errors of the others");
        }
        if (newY.length != newData.rows()) {
            throw new IllegalArgumentException("there are " + newY.length + " responses and " + newData.rows() + " rows");
        }
        double[] yHat = predict(newData, 0.95, false, summarizePosteriorVia, run).get("y_hat");
        double[] e = new double[newY.length];
        Arrays.setAll(e, i -> newY[i] - yHat[i]);
        return new QuantileTestPredictions(yHat, e, Bart.quantileErrors(newY, yHat, quantile));
    }

    /**
     * R's {@code bart_machine_get_sd_posterior()} of a heteroskedastic model: every posterior draw of the standard deviation of the noise at every row.
     * R returns their mean over the draws as {@code sd_hat} too: {@link Matrix#rowMeans()}.
     * This is the noise of such a model, whose sigsq is a constant. The summary prints the smallest,
     * largest and median posterior mean of it over the training rows.
     *
     * @param data new data
     * @return a row per row of the data and a column per draw
     */
    public Matrix bartMachineGetSdPosterior(DataTable data) {
        return bartMachineGetSdPosterior(data, RunOptions.defaults());
    }

    /**
     * {@link #bartMachineGetSdPosterior(DataTable)} with a number of threads.
     *
     * @param data new data
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return a row per row of the data and a column per draw
     */
    public Matrix bartMachineGetSdPosterior(DataTable data, RunOptions run) {
        if (!heteroskedastic) {
            throw new IllegalStateException("This model was not built with heteroskedastic(true).");
        }
        return predict(data, 0.95, true, run).matrix("sd_draws");
    }

    /**
     * The most probable label of every row, of an ordinal model.
     *
     * @param data new data
     * @param run the number of threads and whether R's warning about new columns and levels is printed
     * @return a label per row
     */
    public String[] predictClass(DataTable data, RunOptions run) {
        if (kind != ModelKind.ORDINAL) {
            throw new IllegalStateException("only an ordinal model gives the most probable label; for two classes compare the mean of predict() with a cutoff");
        }
        return Arrays.stream(predict(data, 0.95, false, run).get("class")).mapToObj(c -> labels.get((int) c)).toArray(String[]::new);
    }

    /**
     * R's {@code bart_machine_convergence_diagnostics()} and its {@code print()}, as of a {@link BartModel}, with f(x) of the whole model: the linear part and
     * the random intercepts are in it, unlike in that of {@link #trees()}. It is the latent mean of an ordinal model, and on the scale of log(y) for a model of
     * log(y), for which the result {@code log_response} is 1.
     * The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
     * the printed line says; look at that of f(x).
     *
     * @param training the data the model was fitted to with all their columns, or null when f(x) is not checked ({@code numRows} 0)
     * @param options the rows, thresholds and Geweke fractions
     * @param numThreads the most threads the engine uses
     * @return the diagnostics and R's text
     */
    public ConvergenceDiagnostics bartMachineConvergenceDiagnostics(DataTable training, ConvergenceOptions options, int numThreads) {
        int threads = RunOptions.threads(numThreads).numThreads();
        return handle.use(model -> ConvergenceDiagnostics.of(training, options, (table, numRows, rows, out) ->
                (int) Native.EXTENDED_CONVERGENCE_DIAGNOSTICS.invokeExact(model, table, numRows, rows, options.rhatThreshold(), options.gewekeFrac1(),
                        options.gewekeFrac2(), options.gewekeZThreshold(), threads, out), (results, buffer, size) ->
                (int) Native.CONVERGENCE_TEXT.invokeExact(results, options.maxRowsShown(), buffer, size)));
    }

    /**
     * {@link #bartMachineConvergenceDiagnostics(DataTable, ConvergenceOptions, int)} with R's defaults: also f(x) at 50 evenly spaced training rows.
     *
     * @param training the data the model was fitted to (a model does not keep them)
     * @return the diagnostics and R's text
     */
    public ConvergenceDiagnostics bartMachineConvergenceDiagnostics(DataTable training) {
        return bartMachineConvergenceDiagnostics(training, ConvergenceOptions.defaults(), RunOptions.defaults().numThreads());
    }

    /**
     * R's {@code bart_machine_convergence_diagnostics()} without f(x): sigma^2, k and the number of leaves. For a model that was loaded.
     *
     * @return the diagnostics and R's text
     */
    public ConvergenceDiagnostics bartMachineConvergenceDiagnostics() {
        return bartMachineConvergenceDiagnostics(null, new ConvergenceOptions(0, null, 1.01, 0.1, 0.5, 1.96, 10), 1);
    }

    /**
     * {@link #pdPlot(DataTable, String, double[], double, boolean, RunOptions)} with a figure with 95% credible bands and all threads.
     *
     * @param data the data to average over, such as the training data
     * @param j a feature of {@link #trees()}, or one of {@link #linearCovariates()}
     * @param values the values of the feature
     * @return the averages and the figure
     */
    public OrdinalPartialDependence pdPlot(DataTable data, String j, double[] values) {
        return pdPlot(data, j, values, 0.95, true, RunOptions.defaults());
    }

    /**
     * R's {@code pd_plot()} of an ordinal model: the probability of every level and the latent mean, averaged over the rows of the data, when a feature has each of the values in
     * all rows. The figure has a panel per level.
     *
     * @param data the data to average over, such as the training data
     * @param j a feature of {@link #trees()}, or one of {@link #linearCovariates()}
     * @param values the values of the feature
     * @param confLevel the probability of the credible bands in the figure, such as 0.95
     * @param plot whether the result has the figure
     * @param run the number of threads
     * @return the averages and, with {@code plot}, the figure (else null)
     */
    public OrdinalPartialDependence pdPlot(DataTable data, String j, double[] values, double confLevel, boolean plot, RunOptions run) {
        if (kind != ModelKind.ORDINAL) {
            throw new IllegalStateException("pdPlot is for ordinal models here: R has none for the others with additions to the sampler");
        }
        List<String> names = new java.util.ArrayList<>();
        try (BartModel trees = trees()) {
            names.addAll(trees.featureNames());
        }
        names.addAll(linearCovariates);
        int at = names.indexOf(j);
        if (at < 0) {
            throw new IllegalArgumentException("the model has no feature \"" + j + "\"; it has " + names);
        }
        Results r = handle.results(data, (model, table, out, arena) -> (int) Native.ORDINAL_PARTIAL_DEPENDENCE.invokeExact(model, table, at,
                arena.allocateFrom(JAVA_DOUBLE, values.length == 0 ? new double[1] : values), values.length, run.numThreads(), out));
        double[] all = r.get("averages");
        int block = values.length * numDraws;
        java.util.Map<String, Matrix> averages = new java.util.LinkedHashMap<>();
        for (int k = 0; k < labels.size(); k++) {
            averages.put(labels.get(k), new Matrix(values.length, numDraws, Arrays.copyOfRange(all, block * k, block * (k + 1))));
        }
        return new OrdinalPartialDependence(values.clone(), averages, r.matrix("latent"), plot ? Plots.pdPlotMulticlass(values, averages, confLevel, j) : null);
    }

    /**
     * R's {@code get_linear_part()}: what the model has of {@code beta} (draws x linear covariates, per unit of each), {@code random_intercepts} (draws x
     * groups) and {@code tau_sq} (their variance, per draw), on the scale of the response (the probit scale of classification and ordinal models).
     *
     * @return the draws
     */
    public Results getLinearPart() {
        return handle.results((model, out, arena) -> (int) Native.EXTENDED_LINEAR_PART.invokeExact(model, out));
    }

    /**
     * R's {@code get_cutpoints()} of an ordinal model.
     *
     * @return a row per draw and a column per cutpoint, one less than labels
     */
    public Matrix getCutpoints() {
        return handle.results((model, out, arena) -> (int) Native.EXTENDED_CUTPOINTS.invokeExact(model, out)).matrix("cutpoints");
    }

    /**
     * {@link #getErrorDensity(double[], double, RunOptions)} with R's defaults: 201 equally spaced points between the 0.001 and the 0.999 quantile of an error, and 95%
     * credible intervals.
     *
     * @return the density of the errors
     */
    public Results getErrorDensity() {
        return getErrorDensity(null, 0.95, RunOptions.defaults());
    }

    /**
     * R's {@code get_error_density()} of a model with nonparametric errors: the density of the errors y - E(y | x), on the scale of the response.
     *
     * @param grid the errors at which the density is wanted, or null for the default
     * @param confLevel the probability of the credible intervals of the density, such as 0.95
     * @param run the number of threads
     * @return {@code grid}; {@code density} (its posterior mean, the predictive density of an error); {@code intervals} (points x 2);
     *     {@code density_posterior_samples} (points x draws); and by draw {@code num_clusters}, the number of clusters of the training rows, and {@code concentration}
     */
    public Results getErrorDensity(double[] grid, double confLevel, RunOptions run) {
        if (grid != null && grid.length == 0) {
            throw new IllegalArgumentException("the grid must have a point");
        }
        int points = grid == null ? 0 : grid.length;
        return handle.results((model, out, arena) -> {
            MemorySegment at = grid == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_DOUBLE, grid);
            return (int) Native.EXTENDED_ERROR_DENSITY.invokeExact(model, at, points, confLevel, run.numThreads(), out);
        });
    }

    /**
     * R's {@code bart_machine_aft_survival()}: survival curves of a censored model of a time or of its logarithm (an accelerated failure time model).
     *
     * @param data new data
     * @param times increasing times
     * @param logScale whether the response is the logarithm of the time
     * @param rmstHorizon the end of the restricted mean survival time, or NaN for the last of the times
     * @param confLevel the probability of the intervals, such as 0.95
     * @param keepDraws whether to return the draws of the median and of the restricted mean too
     * @param run the number of threads and whether R's warning about new columns and levels is printed
     * @return the names of {@link WrapperModel#predictSurvival}: {@code survival_mean} (times x rows), {@code median_estimate}, {@code rmst_mean}, ...
     */
    public Results bartMachineAftSurvival(DataTable data, double[] times, boolean logScale, double rmstHorizon, double confLevel, boolean keepDraws, RunOptions run) {
        handle.warnOfNewData(data, run, Native.EXTENDED_NEW_DATA_WARNING);
        int log = logScale ? 1 : 0;
        int keep = keepDraws ? 1 : 0;
        return handle.results(data, (model, table, out, arena) -> {
            MemorySegment at = arena.allocateFrom(JAVA_DOUBLE, times.length == 0 ? new double[1] : times);
            return (int) Native.EXTENDED_AFT_SURVIVAL.invokeExact(model, table, at, times.length, log, rmstHorizon, confLevel, keep, run.numThreads(), out);
        });
    }

    /**
     * What only fitting gives (none after loading): {@code in_sample_mean}; ordinal also {@code class_probs}, {@code class} (from 0) and
     * {@code misclassification_error}.
     *
     * @return the results, empty for a model that was loaded
     */
    public Results fitResults() {
        return handle.results((model, out, arena) -> (int) Native.EXTENDED_FIT_RESULTS.invokeExact(model, out));
    }

    /**
     * The trees as a model of its own, for what is asked about trees: features, split counts and inclusion proportions, tree shapes, the draws of sigma^2,
     * the record of the sampler. Its predictions leave the other parts of this model out.
     *
     * @return the model, to be closed on its own
     */
    public BartModel trees() {
        ClassLabels names = classification ? new ClassLabels(labels.get(1), labels.get(0)) : null;
        return handle.use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.EXTENDED_TREES.invokeExact(model, out));
                return BartModel.of(out.get(ADDRESS, 0), names);
            }
        });
    }

    /**
     * The text R's {@code summary()} and {@code print()} show for the model, line for line. {@link #toString()} stays one line.
     *
     * @return the text, ending in a newline
     */
    public String summary() {
        return handle.use(model -> Native.text((buffer, size) -> (int) Native.EXTENDED_SUMMARY.invokeExact(model, buffer, size)));
    }

    /**
     * The text of {@link #summary()} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param test rows that the model was not fitted to, and their responses
     * @return the text, ending in a newline
     */
    public String summary(HeldOutData test) {
        return summary(test, RunOptions.defaults());
    }

    /**
     * The text of {@link #summary()} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param test rows that the model was not fitted to, and their responses
     * @param run the number of threads, and whether to print to the standard error R's warning if a few extreme draws rule some of the means of a model of
     *     log(y), and so the RMSE
     * @return the text, ending in a newline
     */
    public String summary(HeldOutData test, RunOptions run) {
        return handle.use(model -> test.in(summary(), codedClasses(), false, run, (table, y, out) ->
                (int) Native.EXTENDED_HELD_OUT_ERRORS.invokeExact(model, table, y, run.numThreads(), out)));
    }

    /** The classes in the order of their codes; null for a regression. */
    List<String> codedClasses() {
        return kind == ModelKind.ORDINAL ? labels : classification ? List.of(labels.get(1), labels.get(0)) : null;
    }

    /**
     * The list that R's {@code summary()} returns, unrounded. An ordinal model has {@code misclassification_error}, but no {@code rhat}.
     *
     * @return the numbers behind {@link #summary()}
     */
    public SummaryValues summaryValues() {
        String predType = kind == ModelKind.ORDINAL ? "ordinal" : classification ? "classification" : "regression";
        return SummaryValues.of(predType, handle.results((model, out, arena) -> (int) Native.EXTENDED_SUMMARY_VALUES.invokeExact(model, out)));
    }

    /**
     * The list of {@link #summaryValues()} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param test rows that the model was not fitted to, and their responses
     * @return the numbers behind {@link #summary(HeldOutData)}
     */
    public SummaryValues summaryValues(HeldOutData test) {
        return summaryValues(test, RunOptions.defaults());
    }

    /**
     * The list of {@link #summaryValues()} with the held-out errors, as R's {@code summary(new_data = , new_y = )}. That of a model of log(y) also has
     * {@code unreliable_means}, as the results of {@code predict}.
     *
     * @param test rows that the model was not fitted to, and their responses
     * @param run as for {@link #summary(HeldOutData, RunOptions)}
     * @return the numbers behind {@link #summary(HeldOutData, RunOptions)}
     */
    public SummaryValues summaryValues(HeldOutData test, RunOptions run) {
        return summaryValues().with(handle.use(model -> test.values(codedClasses(), false, run, (table, y, out) ->
                (int) Native.EXTENDED_HELD_OUT_ERRORS.invokeExact(model, table, y, run.numThreads(), out))));
    }

    /**
     * R's {@code generics::glance()}: the size, fit and convergence of the model in one row. ({@code tidy()} is that of the {@link #trees()}.)
     *
     * @return the row
     */
    public Glance glance() {
        return summaryValues().glance();
    }

    /**
     * R's {@code check_assumption_error_normality()}, as {@link BartModel#checkAssumptionErrorNormality}. Only for a regression that was fitted in this program.
     *
     * @return the tests, the residuals and the figure
     */
    public AssumptionChecks checkAssumptionErrorNormality() {
        return checkAssumptionErrorNormality(true);
    }

    /**
     * {@link #checkAssumptionErrorNormality()} with or without the plot.
     *
     * @param plot whether the result has the figure
     * @return the tests and the residuals
     */
    public AssumptionChecks checkAssumptionErrorNormality(boolean plot) {
        try (BartModel trees = trees()) {
            return trees.checkAssumptionErrorNormality(plot);
        }
    }

    /** Frees the model's memory, after the calls that still use it. Closing it again does nothing. */
    @Override
    public void close() {
        handle.close();
    }

    @Override
    public String toString() {
        List<String> parts = new ArrayList<>(List.of(kind.label()));
        if (!linearCovariates.isEmpty()) {
            parts.add("linear covariates " + linearCovariates);
        }
        if (randomIntercepts != null) {
            parts.add("random intercepts of " + randomIntercepts);
        }
        return "ExtendedModel[" + String.join(", ", parts) + ", " + numDraws + " draws]";
    }
}
