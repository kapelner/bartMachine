package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;

import java.io.IOException;
import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * A Bayesian causal forest (Hahn, Murray and Carvalho 2020), R's {@code bart_machine_bcf()} and {@code bart_machine_causal(method = "bcf")}: the response
 * is mu(x, propensity) + b(x) treatment + noise, with a forest for mu and one for the effect b. It can be used by several threads at once;
 * {@link #close()} frees its memory, as for {@link BartModel}.
 *
 * <p>Results are {@link Results}, named as those of a causal {@link WrapperModel}. The model is saved as version 3 of the model file, which R reads.
 */
public final class BcfModel implements SavedModel {
    final ModelHandle handle;
    private final int numDraws;
    private final int numTrees;
    private final int numEffectTrees;
    private final boolean estimatedPropensity;
    private final List<TrainingColumn> columns;

    /** Takes over the engine's model. */
    private BcfModel(MemorySegment model) {
        handle = new ModelHandle(model, Native.BCF_FREE);
        numDraws = Native.get(() -> (int) Native.BCF_NUM_SAMPLES.invokeExact(model));
        numTrees = Native.get(() -> (int) Native.BCF_NUM_TREES.invokeExact(model));
        numEffectTrees = Native.get(() -> (int) Native.BCF_NUM_EFFECT_TREES.invokeExact(model));
        estimatedPropensity = Native.get(() -> (int) Native.BCF_ESTIMATED_PROPENSITY.invokeExact(model)) != 0;
        int numColumns = Native.get(() -> (int) Native.BCF_NUM_COLUMNS.invokeExact(model));
        columns = java.util.stream.IntStream.range(0, numColumns).mapToObj(j -> new TrainingColumn(
                Native.get(() -> Native.string((MemorySegment) Native.BCF_COLUMN_NAME.invokeExact(model, j))),
                ExtendedModel.texts(Native.get(() -> (int) Native.BCF_COLUMN_NUM_LEVELS.invokeExact(model, j)),
                        l -> Native.get(() -> Native.string((MemorySegment) Native.BCF_COLUMN_LEVEL.invokeExact(model, j, l)))))).toList();
    }

    /**
     * The settings of the forest of mu and of the sampler that the engine starts from, R's of {@code bart_machine_bcf()} (200 trees, 500 iterations of
     * burn-in, 1000 samples), which are not those of {@link BartOptions#defaults()}.
     *
     * @return the defaults; change them with {@link BartOptions#toBuilder()}
     */
    public static BartOptions defaultOptions() {
        return BartOptions.ofBcf();
    }

    /** {@link Bart#bartMachineBcf}. */
    static BcfModel fit(DataTable covariates, double[] treatment, double[] y, BartOptions options, BcfOptions bcfOptions, RunOptions run) {
        return fitted(fitOrStart(covariates, treatment, y, options, bcfOptions, run, false));
    }

    /** {@link Bart#bartMachineBcfNoWait}. */
    static BartMachineBuild<BcfModel> start(DataTable covariates, double[] treatment, double[] y, BartOptions options, BcfOptions bcfOptions, RunOptions run) {
        run.refuseProgress();
        return new BartMachineBuild<>(fitOrStart(covariates, treatment, y, options, bcfOptions, run, true), run.verbose(),
                done -> fitted(BartModel.modelOf(done, Native.BUILD_BCF)));
    }

    /** A model that was fitted here, not loaded: warns of a covariate that has another name in the trees. */
    private static BcfModel fitted(MemorySegment fit) {
        BcfModel done = new BcfModel(fit);
        done.handle.use(model -> {
            Native.warning((buffer, size) -> (int) Native.BCF_FIT_WARNING.invokeExact(model, buffer, size));
            return null;
        });
        return done;
    }

    /** The engine's model or, with start, its build. */
    private static MemorySegment fitOrStart(DataTable covariates, double[] treatment, double[] y, BartOptions options, BcfOptions bcfOptions, RunOptions run, boolean start) {
        run.refuseTreeIllustrations("Bayesian causal forests");
        if (treatment.length != y.length) {
            throw new IllegalArgumentException("the treatment has " + treatment.length + " values, the response " + y.length);
        }
        MemorySegment[] model = new MemorySegment[1];
        Bart.call(covariates, Response.numeric(y), options, run, (table, response, o, progress, stub, arena) -> {
            MemorySegment z = arena.allocateFrom(JAVA_DOUBLE, treatment);
            MemorySegment b = bcfOptions.forCall(covariates.rows(), arena);
            if (run.verbose()) {
                Native.message((buffer, size) -> (int) Native.BCF_FIT_MESSAGES.invokeExact(b, buffer, size));
            }
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> start ? (int) Native.FIT_BCF_START.invokeExact(table, z, response, o, b, run.numThreads(), out)
                    : (int) Native.FIT_BCF.invokeExact(table, z, response, o, b, run.numThreads(), stub, MemorySegment.NULL, out), progress);
            model[0] = out.get(ADDRESS, 0);
        });
        return model[0];
    }

    /**
     * Reads a model from the bytes that {@link #toBytes()} gives.
     *
     * @param bytes the content of a model file
     * @return the model
     */
    public static BcfModel fromBytes(byte[] bytes) {
        return new BcfModel(ModelHandle.deserialize(bytes, Native.BCF_DESERIALIZE));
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
        return handle.serialize(Native.BCF_SERIALIZE);
    }

    /**
     * Which kind of model it is.
     *
     * @return {@link ModelKind#BCF}
     */
    @Override
    public ModelKind kind() {
        return ModelKind.BCF;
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
     * The number of trees of the forest of mu.
     *
     * @return the number of trees
     */
    public int numTrees() {
        return numTrees;
    }

    /**
     * The number of trees of the forest of the effect.
     *
     * @return the number of trees
     */
    public int numEffectTrees() {
        return numEffectTrees;
    }

    /**
     * Whether the model has a model of the propensity, so that new rows need no scores.
     *
     * @return false if it was given the scores
     */
    public boolean estimatedPropensity() {
        return estimatedPropensity;
    }

    /**
     * The columns of the covariates that the model was built with, which new data need too.
     *
     * @return the columns, in order
     */
    public List<TrainingColumn> trainingColumns() {
        return columns;
    }

    /**
     * The average effects over the training rows: {@code num_units}, {@code num_treated}, {@code ate_draws}; of a model that
     * {@link #fit} built, but not of one that was loaded, also {@code att_draws}, {@code atc_draws}, {@code estimates} (3 x 4: ATE, ATT, ATC by mean,
     * sd, lower, upper), {@code num_averaged} and {@code num_flagged}.
     *
     * @return the results
     */
    public Results summaryValues() {
        return handle.results((model, out, arena) -> (int) Native.BCF_RESULTS.invokeExact(model, out));
    }

    /**
     * What only fitting gives, at the training rows (none after loading): {@code cate_draws}, {@code cate_mean}, ..., {@code propensity},
     * {@code flagged}.
     *
     * @return the results, empty for a model that was loaded
     */
    public Results fitResults() {
        return handle.results((model, out, arena) -> (int) Native.BCF_FIT_RESULTS.invokeExact(model, out));
    }

    /**
     * R's {@code bcf_effects()}: the effects at new rows.
     *
     * @param covariates new rows; missing values are imputed as those of the training data were ({@link BcfOptions.Builder#impute})
     * @param propensity the rows' propensity scores, needed if the model was given its scores; else null
     * @param confLevel the probability of the intervals, such as 0.95
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return {@code ate_draws} (the mean effect over the rows, per draw), {@code cate_draws} (rows x draws), {@code cate_mean}, {@code cate_sd},
     *     {@code cate_lower}, {@code cate_upper}, {@code mu_0}, {@code mu_1}, {@code sd_0}, {@code sd_1}
     */
    public Results bcfEffects(DataTable covariates, double[] propensity, double confLevel, RunOptions run) {
        if (propensity != null) {
            checkScores(propensity, covariates.rows());
        }
        handle.warnOfNewData(covariates, run, Native.BCF_NEW_DATA_WARNING);
        return handle.results(covariates, (model, table, out, arena) -> {
            MemorySegment scores = propensity == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_DOUBLE, propensity);
            return (int) Native.BCF_EFFECTS.invokeExact(model, table, scores, confLevel, run.numThreads(), out);
        });
    }

    static void checkScores(double[] scores, int rows) {
        if (scores.length != rows) {
            throw new IllegalArgumentException("there are " + scores.length + " propensity scores, the covariates have " + rows + " rows");
        }
    }

    /**
     * The text R's {@code print()} shows for the model, line for line. {@link #toString()} stays one line.
     *
     * @return the text, ending in a newline
     */
    public String summary() {
        return handle.use(model -> Native.text((buffer, size) -> (int) Native.BCF_SUMMARY_TEXT.invokeExact(model, buffer, size)));
    }

    /**
     * R's {@code tidy()} of a causal model with {@code method = "bcf"}: the average effects ATE, ATT and ATC with their credible intervals. Only for a
     * model that was fitted in this program: a file holds the draws of the ATE only ({@link #summaryValues()}).
     *
     * @param confLevel the probability of the intervals, such as 0.95
     * @return the three effects
     */
    public List<AverageEffect> tidy(double confLevel) {
        return AverageEffect.of(summaryValues(), confLevel);
    }

    /**
     * R's {@code augment()} of a causal model with {@code method = "bcf"}: the columns of {@link WrapperModel#augment}. Only for a model that was fitted in
     * this program.
     *
     * @param treatment the treatment that the model was fitted to, which it does not keep
     * @return the columns
     */
    public Map<String, double[]> augment(double[] treatment) {
        return AverageEffect.augment(fitResults(), treatment);
    }

    /** Frees the model's memory, after the calls that still use it. Closing it again does nothing. */
    @Override
    public void close() {
        handle.close();
    }

    @Override
    public String toString() {
        return "BcfModel[" + numTrees + " trees, " + numEffectTrees + " effect trees, " + numDraws + " draws]";
    }
}
