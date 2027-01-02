package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_BYTE;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;
import static java.lang.foreign.ValueLayout.JAVA_LONG;

import java.io.IOException;
import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.ref.Cleaner;
import java.lang.ref.Reference;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Function;

/**
 * A model built on BART fits, as R's {@code bart_machine_causal()}, {@code bart_machine_survival()}, {@code bart_machine_competing_risks()},
 * {@code bart_machine_recurrent()}, {@code bart_machine_hurdle()} and {@code bart_machine_count()}: one class for the six {@linkplain ModelKind kinds}, whose methods for another
 * kind throw {@link IllegalArgumentException} with the engine's message. It can be used by several threads at once.
 *
 * <p>Results are {@link Results}: named arrays, with R's names. {@link #summaryValues()} is what R's {@code print()} and {@code $estimates} show,
 * {@link #fitResults()} what only fitting gives (none after loading). The model is saved as version 3 of the model file, which R's
 * {@code bart_machine_load()} reads, and {@link Bart#bartMachineLoad(Path)} reads any file. {@link #close()} frees its memory, as for {@link BartModel}.
 */
public final class WrapperModel implements SavedModel {
    private static final Cleaner CLEANER = Cleaner.create();

    /** The engine's model. It is freed when it is closed and no call uses it. */
    private static final class Handle implements Runnable {
        private final MemorySegment model;
        private int users;
        private boolean closed;

        Handle(MemorySegment model) {
            this.model = model;
        }

        synchronized void enter() {
            if (closed) {
                throw new IllegalStateException("the model is closed");
            }
            users++;
        }

        synchronized void leave() {
            users--;
            free();
        }

        @Override
        public synchronized void run() {
            if (!closed) {
                closed = true;
                free();
            }
        }

        private void free() {
            if (closed && users == 0) {
                Native.get(() -> {
                    Native.WRAPPER_FREE.invokeExact(model);
                    return null;
                });
            }
        }
    }

    private final Handle handle;
    private final Cleaner.Cleanable cleanable;
    private final ModelKind kind;
    private final boolean useMissingData;
    private final int numDraws;
    private final List<String> roles;
    private final int[] numTrees;
    private final List<String> features;
    private final List<TrainingColumn> columns;
    private final String eventLevel;

    /** Takes over the engine's model. */
    private WrapperModel(MemorySegment model) {
        this.handle = new Handle(model);
        this.cleanable = CLEANER.register(this, handle);
        this.kind = ModelKind.of(Native.get(() -> (int) Native.WRAPPER_KIND.invokeExact(model)));
        this.useMissingData = Native.get(() -> (int) Native.WRAPPER_USE_MISSING_DATA.invokeExact(model)) != 0;
        this.numDraws = Native.get(() -> (int) Native.WRAPPER_NUM_SAMPLES.invokeExact(model));
        int numRoles = Native.get(() -> (int) Native.WRAPPER_NUM_ROLES.invokeExact(model));
        List<String> names = new ArrayList<>();
        this.numTrees = new int[numRoles];
        for (int r = 0; r < numRoles; r++) {
            int at = r;
            names.add(Native.get(() -> Native.string((MemorySegment) Native.WRAPPER_ROLE.invokeExact(model, at))));
            numTrees[r] = Native.get(() -> (int) Native.WRAPPER_NUM_TREES.invokeExact(model, at));
        }
        this.roles = List.copyOf(names);
        names = new ArrayList<>();
        int numFeatures = Native.get(() -> (int) Native.WRAPPER_NUM_FEATURES.invokeExact(model));
        for (int j = 0; j < numFeatures; j++) {
            int at = j;
            names.add(Native.get(() -> Native.string((MemorySegment) Native.WRAPPER_FEATURE_NAME.invokeExact(model, at))));
        }
        this.features = List.copyOf(names);
        List<TrainingColumn> found = new ArrayList<>();
        int numColumns = Native.get(() -> (int) Native.WRAPPER_NUM_COLUMNS.invokeExact(model));
        for (int j = 0; j < numColumns; j++) {
            int at = j;
            List<String> levels = new ArrayList<>();
            int numLevels = Native.get(() -> (int) Native.WRAPPER_COLUMN_NUM_LEVELS.invokeExact(model, at));
            for (int l = 0; l < numLevels; l++) {
                int level = l;
                levels.add(Native.get(() -> Native.string((MemorySegment) Native.WRAPPER_COLUMN_LEVEL.invokeExact(model, at, level))));
            }
            found.add(new TrainingColumn(Native.get(() -> Native.string((MemorySegment) Native.WRAPPER_COLUMN_NAME.invokeExact(model, at))),
                    List.copyOf(levels)));
        }
        this.columns = List.copyOf(found);
        this.eventLevel = Native.get(() -> Native.string((MemorySegment) Native.WRAPPER_EVENT_LEVEL.invokeExact(model)));
    }

    /** A call of a function of the engine that fits a model or, in the background, starts a build of it: {@code out} gets either. */
    @FunctionalInterface
    private interface FitCall {
        int run(MemorySegment table, MemorySegment options, MemorySegment wrapperOptions, MemorySegment progress, MemorySegment out, Arena arena)
                throws Throwable;
    }

    private static BartMachineBuild<WrapperModel> building(MemorySegment build, RunOptions run) {
        return new BartMachineBuild<>(build, run.verbose(), done -> fitted(BartModel.modelOf(done, Native.BUILD_WRAPPER)));
    }

    /** A model that was fitted here, not loaded: warns of a covariate that has another name in the trees. */
    private static WrapperModel fitted(MemorySegment fit) {
        WrapperModel done = new WrapperModel(fit);
        done.use(model -> {
            Native.warning((buffer, size) -> (int) Native.WRAPPER_FIT_WARNING.invokeExact(model, buffer, size));
            return null;
        });
        return done;
    }

    /** The engine's model or, with start, its build. */
    private static MemorySegment fitOrStart(DataTable covariates, int numValues, BartOptions options, WrapperOptions wrapperOptions, RunOptions run,
            boolean start, List<String> added, FitCall call) {
        if (start) {
            run.refuseProgress();
        }
        run.refuseTreeIllustrations("the models built on the fits");
        if (numValues != covariates.rows()) {
            throw new IllegalArgumentException("the response has " + numValues + " values, the covariates " + covariates.rows() + " rows");
        }
        MemorySegment[] model = new MemorySegment[1];
        covariates.use((table, arena) -> {
            MemorySegment o = options.forCall(covariates, false, added, arena);
            MemorySegment w = wrapperOptions.forCall(arena);
            Native.ProgressCall progress = Native.ProgressCall.of(run);
            MemorySegment stub = Native.ProgressCall.stub(progress, arena);
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> call.run(table, o, w, stub, out, arena), progress);
            model[0] = out.get(ADDRESS, 0);
        });
        return model[0];
    }

    /** {@link Bart#bartMachineCausal}. */
    static WrapperModel fitCausal(DataTable covariates, double[] treatment, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return fitted(causal(covariates, treatment, y, options, wrapperOptions, run, false));
    }

    /** {@link Bart#bartMachineCausalNoWait}. */
    static BartMachineBuild<WrapperModel> startCausal(DataTable covariates, double[] treatment, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return building(causal(covariates, treatment, y, options, wrapperOptions, run, true), run);
    }

    private static MemorySegment causal(DataTable covariates, double[] treatment, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run,
            boolean start) {
        if (treatment.length != y.length) {
            throw new IllegalArgumentException("the treatment has " + treatment.length + " values, the response " + y.length);
        }
        List<String> added = wrapperOptions.hasPropensityScore() ? List.of("treatment", "propensity_score") : List.of("treatment");
        return fitOrStart(covariates, y.length, options, wrapperOptions, run, start, added, (table, o, w, stub, out, arena) -> {
            MemorySegment z = arena.allocateFrom(JAVA_DOUBLE, treatment);
            MemorySegment response = arena.allocateFrom(JAVA_DOUBLE, y);
            return start ? (int) Native.FIT_CAUSAL_START.invokeExact(table, z, response, o, w, run.numThreads(), out)
                    : (int) Native.FIT_CAUSAL.invokeExact(table, z, response, o, w, run.numThreads(), stub, MemorySegment.NULL, out);
        });
    }

    /** {@link Bart#bartMachineSurvival}. */
    static WrapperModel fitSurvival(DataTable covariates, double[] time, int[] event, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return fitted(survival(covariates, time, event, options, wrapperOptions, run, false));
    }

    /** {@link Bart#bartMachineSurvivalNoWait}. */
    static BartMachineBuild<WrapperModel> startSurvival(DataTable covariates, double[] time, int[] event, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return building(survival(covariates, time, event, options, wrapperOptions, run, true), run);
    }

    private static MemorySegment survival(DataTable covariates, double[] time, int[] event, BartOptions options, WrapperOptions wrapperOptions, RunOptions run,
            boolean start) {
        for (int e : event) {
            if (e != 0 && e != 1) {
                throw new IllegalArgumentException("the events of survival are 0 (censored) or 1; use bartMachineCompetingRisks() for more types");
            }
        }
        return events(covariates, time, event, options, wrapperOptions, run, start);
    }

    /** {@link Bart#bartMachineCompetingRisks}. */
    static WrapperModel fitCompetingRisks(DataTable covariates, double[] time, int[] event, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return fitted(competingRisks(covariates, time, event, options, wrapperOptions, run, false));
    }

    /** {@link Bart#bartMachineCompetingRisksNoWait}. */
    static BartMachineBuild<WrapperModel> startCompetingRisks(DataTable covariates, double[] time, int[] event, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return building(competingRisks(covariates, time, event, options, wrapperOptions, run, true), run);
    }

    private static MemorySegment competingRisks(DataTable covariates, double[] time, int[] event, BartOptions options, WrapperOptions wrapperOptions, RunOptions run,
            boolean start) {
        int max = 0;
        for (int e : event) {
            max = Math.max(max, e);
        }
        if (max < 2) {
            throw new IllegalArgumentException("competing risks need at least two types of event (codes 1, 2, ...); use bartMachineSurvival() for one");
        }
        return events(covariates, time, event, options, wrapperOptions, run, start);
    }

    private static MemorySegment events(DataTable covariates, double[] time, int[] event, BartOptions options, WrapperOptions wrapperOptions,
            RunOptions run, boolean start) {
        if (time.length != event.length) {
            throw new IllegalArgumentException("the times have " + time.length + " values, the events " + event.length);
        }
        return fitOrStart(covariates, time.length, options, wrapperOptions, run, start, List.of("time"), (table, o, w, stub, out, arena) -> {
            MemorySegment t = arena.allocateFrom(JAVA_DOUBLE, time);
            MemorySegment e = arena.allocateFrom(JAVA_INT, event);
            return start ? (int) Native.FIT_EVENTS_START.invokeExact(table, t, e, o, w, run.numThreads(), out)
                    : (int) Native.FIT_EVENTS.invokeExact(table, t, e, o, w, run.numThreads(), stub, MemorySegment.NULL, out);
        });
    }

    /** {@link Bart#bartMachineRecurrent}. */
    static WrapperModel fitRecurrent(DataTable covariates, double[][] eventTimes, double[] endTime, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return fitted(recurrent(covariates, eventTimes, endTime, options, wrapperOptions, run, false));
    }

    /** {@link Bart#bartMachineRecurrentNoWait}. */
    static BartMachineBuild<WrapperModel> startRecurrent(DataTable covariates, double[][] eventTimes, double[] endTime, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return building(recurrent(covariates, eventTimes, endTime, options, wrapperOptions, run, true), run);
    }

    private static MemorySegment recurrent(DataTable covariates, double[][] eventTimes, double[] endTime, BartOptions options, WrapperOptions wrapperOptions, RunOptions run,
            boolean start) {
        if (eventTimes.length != endTime.length) {
            throw new IllegalArgumentException("there are " + eventTimes.length + " histories and " + endTime.length + " end times");
        }
        return fitOrStart(covariates, endTime.length, options, wrapperOptions, run, start, List.of("time", "num_previous", "time_since"),
                (table, o, w, stub, out, arena) -> {
                    MemorySegment offsets = offsets(eventTimes, arena);
                    MemorySegment times = flat(eventTimes, arena);
                    MemorySegment end = arena.allocateFrom(JAVA_DOUBLE, endTime);
                    return start ? (int) Native.FIT_RECURRENT_START.invokeExact(table, offsets, times, end, o, w, run.numThreads(), out)
                            : (int) Native.FIT_RECURRENT.invokeExact(table, offsets, times, end, o, w, run.numThreads(), stub, MemorySegment.NULL, out);
                });
    }

    /** {@link Bart#bartMachineHurdle}. */
    static WrapperModel fitHurdle(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return fitted(hurdle(covariates, y, options, wrapperOptions, run, false));
    }

    /** {@link Bart#bartMachineHurdleNoWait}. */
    static BartMachineBuild<WrapperModel> startHurdle(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return building(hurdle(covariates, y, options, wrapperOptions, run, true), run);
    }

    private static MemorySegment hurdle(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run,
            boolean start) {
        return fitOrStart(covariates, y.length, options, wrapperOptions, run, start, List.of(), (table, o, w, stub, out, arena) -> {
            MemorySegment response = arena.allocateFrom(JAVA_DOUBLE, y);
            return start ? (int) Native.FIT_HURDLE_START.invokeExact(table, response, o, w, run.numThreads(), out)
                    : (int) Native.FIT_HURDLE.invokeExact(table, response, o, w, run.numThreads(), stub, MemorySegment.NULL, out);
        });
    }

    /** {@link Bart#bartMachineCount}. */
    static WrapperModel fitCount(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return fitted(count(covariates, y, options, wrapperOptions, run, false));
    }

    /** {@link Bart#bartMachineCountNoWait}. */
    static BartMachineBuild<WrapperModel> startCount(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return building(count(covariates, y, options, wrapperOptions, run, true), run);
    }

    private static MemorySegment count(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run,
            boolean start) {
        double[] exposure = wrapperOptions.exposure();
        if (exposure != null && exposure.length != covariates.rows()) {
            throw new IllegalArgumentException("the exposure has " + exposure.length + " values, the covariates " + covariates.rows() + " rows");
        }
        return fitOrStart(covariates, y.length, options, wrapperOptions, run, start, List.of(), (table, o, w, stub, out, arena) -> {
            MemorySegment response = arena.allocateFrom(JAVA_DOUBLE, y);
            return start ? (int) Native.FIT_COUNT_START.invokeExact(table, response, o, w, run.numThreads(), out)
                    : (int) Native.FIT_COUNT.invokeExact(table, response, o, w, run.numThreads(), stub, MemorySegment.NULL, out);
        });
    }

    private static MemorySegment offsets(double[][] eventTimes, Arena arena) {
        int[] offsets = new int[eventTimes.length + 1];
        for (int i = 0; i < eventTimes.length; i++) {
            offsets[i + 1] = Math.addExact(offsets[i], eventTimes[i].length);
        }
        return arena.allocateFrom(JAVA_INT, offsets);
    }

    private static MemorySegment flat(double[][] eventTimes, Arena arena) {
        double[] all = new double[1];
        int total = 0;
        for (double[] h : eventTimes) {
            total += h.length;
        }
        if (total > 0) {
            all = new double[total];
            int at = 0;
            for (double[] h : eventTimes) {
                System.arraycopy(h, 0, all, at, h.length);
                at += h.length;
            }
        }
        return arena.allocateFrom(JAVA_DOUBLE, all);
    }

    /**
     * Reads a model from the bytes that {@link #toBytes()} gives.
     *
     * @param bytes the content of a file of a model
     * @return the model
     */
    public static WrapperModel fromBytes(byte[] bytes) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment buffer = arena.allocate(Math.max(1, bytes.length));
            MemorySegment.copy(bytes, 0, buffer, JAVA_BYTE, 0, bytes.length);
            MemorySegment out = arena.allocate(ADDRESS);
            long size = bytes.length;
            Native.call(() -> (int) Native.WRAPPER_DESERIALIZE.invokeExact(buffer, size, out));
            return new WrapperModel(out.get(ADDRESS, 0));
        }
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
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment size = arena.allocate(JAVA_LONG);
                Native.call(() -> (int) Native.WRAPPER_SERIALIZE.invokeExact(model, MemorySegment.NULL, size));
                MemorySegment buffer = arena.allocate(BartModel.checkedSize(size.get(JAVA_LONG, 0), 1));
                Native.call(() -> (int) Native.WRAPPER_SERIALIZE.invokeExact(model, buffer, size));
                return buffer.toArray(JAVA_BYTE);
            }
        });
    }

    /**
     * Which kind of model it is.
     *
     * @return one of the kinds from {@link ModelKind#CAUSAL} on
     */
    @Override
    public ModelKind kind() {
        return kind;
    }

    /**
     * Whether the fits allow missing values ({@link BartOptions.Builder#useMissingData(boolean)}).
     *
     * @return whether they do
     */
    public boolean useMissingData() {
        return useMissingData;
    }

    /**
     * The number of posterior draws of every fit.
     *
     * @return the number of draws
     */
    public int numDraws() {
        return numDraws;
    }

    /**
     * The roles of the forests: {@code outcome}, {@code propensity}; {@code event_1}, ...; {@code intensity}; {@code zero}, {@code positive}.
     *
     * @return the roles, in order
     */
    public List<String> roles() {
        return roles;
    }

    /**
     * The number of trees of the forest of a role.
     *
     * @param role one of {@link #roles()}
     * @return the number of trees
     */
    public int numTrees(String role) {
        int at = roles.indexOf(role);
        if (at < 0) {
            throw new IllegalArgumentException("the model has no forest \"" + role + "\"; it has " + roles);
        }
        return numTrees[at];
    }

    /**
     * The features of the covariates' model matrix, as {@link BartModel#featureNames()}.
     *
     * @return their names, in order
     */
    public List<String> featureNames() {
        return features;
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
     * The level of a binary response coded 1, if it was given ({@link WrapperOptions.Builder#eventLevel(String)}).
     *
     * @return the level, or null
     */
    public String eventLevel() {
        return eventLevel;
    }

    /**
     * What the model holds besides its forests: what R's {@code print()} and {@code $estimates} show. Causal effects: {@code estimates} (3 x 4: ATE,
     * ATT, ATC by mean, sd, lower, upper), {@code ate_draws}, {@code att_draws}, {@code atc_draws}, the counts and the settings; survival, competing
     * risks and recurrent events: {@code times}, the counts; hurdle: the counts and the settings; counts:
     * {@code base_rate} (the overall rate), {@code prior_sd} (as used), {@code negative_binomial} (0 or 1), {@code dispersion} (the draws of kappa, none for
     * Poisson) and, negative binomial, {@code dispersion_mean}, {@code dispersion_lower}, {@code dispersion_upper}. Every kind has {@code conf_level}.
     *
     * @return the results
     */
    public Results summaryValues() {
        return results((model, out, arena) -> (int) Native.WRAPPER_SUMMARY.invokeExact(model, out));
    }

    /**
     * The text R's {@code print()} shows for the model (and {@code summaryValues()} for a causal one), line for line. {@link #summaryValues()} gives the numbers
     * and {@link #toString()} one line.
     *
     * @return the text, ending in a newline
     */
    public String summary() {
        return use(model -> Native.text((buffer, size) -> (int) Native.WRAPPER_SUMMARY_TEXT.invokeExact(model, buffer, size)));
    }

    /**
     * What only fitting gives, at the training rows: causal {@code cate_draws}, {@code cate_mean}, ... and {@code flagged}; survival and the
     * others the person-time records ({@code record_subject}, from 0, {@code record_time}, the position in the grid of times, from 0,
     * {@code record_y}, ...); negative binomial counts {@code dispersion_trace}, kappa in every iteration of every chain. None after loading.
     *
     * @return the results, empty for a model that was loaded
     */
    public Results fitResults() {
        // record_time: the C interface gives the position in the grid from 1; Java indexes from 0
        return results((model, out, arena) -> (int) Native.WRAPPER_FIT_RESULTS.invokeExact(model, out)).shifted(-1, "record_time");
    }

    /**
     * R's {@code tidy()} of a causal model: the average effects ATE, ATT and ATC with their credible intervals.
     *
     * @param confLevel the probability of the intervals, such as 0.95
     * @return the three effects
     */
    public List<AverageEffect> tidy(double confLevel) {
        requireCausal();
        return AverageEffect.of(summaryValues(), confLevel);
    }

    /**
     * R's {@code augment()} of a causal model: the columns that it adds to the covariates, a value per training row, by R's names without the dot:
     * {@code treatment}, {@code fitted} (the mean under the treatment that the unit had), {@code mu_0}, {@code mu_1}, {@code cate}, {@code cate_sd},
     * {@code cate_lower}, {@code cate_upper}, {@code flagged} (1 without overlap). Only for a model that was fitted in this program.
     *
     * @param treatment the treatment that the model was fitted to, which it does not keep
     * @return the columns
     */
    public Map<String, double[]> augment(double[] treatment) {
        requireCausal();
        return AverageEffect.augment(fitResults(), treatment);
    }

    private void requireCausal() {
        if (kind() != ModelKind.CAUSAL) {
            throw new IllegalArgumentException("only a causal model has average effects; this one is of kind " + kind().label());
        }
    }

    /**
     * Causal effects at new rows: {@code cate_draws} (rows x draws), {@code cate_mean}, {@code cate_sd}, {@code cate_lower}, {@code cate_upper},
     * {@code mu_0}, {@code mu_1}, {@code sd_0}, {@code sd_1}.
     *
     * @param covariates new rows
     * @param newPropensity their propensity scores if the model was given scores, else null
     * @param confLevel the probability of the intervals, such as 0.95
     * @param numThreads the most threads the engine uses
     * @return the results
     */
    public Results predictCausal(DataTable covariates, double[] newPropensity, double confLevel, int numThreads) {
        int threads = threads(numThreads);
        return results(covariates, (model, table, out, arena) -> {
            MemorySegment scores = newPropensity == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_DOUBLE, newPropensity);
            return (int) Native.WRAPPER_CAUSAL_EFFECTS.invokeExact(model, table, scores, confLevel, threads, out);
        });
    }

    /**
     * {@link #predictCausal(DataTable, double[], double, int)}, with R's warning if asked for.
     *
     * @param covariates new rows
     * @param newPropensity their propensity scores if the model was given scores, else null
     * @param confLevel the probability of the intervals, such as 0.95
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the results
     */
    public Results predictCausal(DataTable covariates, double[] newPropensity, double confLevel, RunOptions run) {
        warnOfNewData(covariates, run);
        return predictCausal(covariates, newPropensity, confLevel, run.numThreads());
    }

    /**
     * Survival and competing risks: the curves at new rows on the grid of times, the restricted mean survival time (RMST) and the median survival
     * time (infinite where the curve does not reach 1/2), and their averages over the rows, as R's {@code predict()}: {@code times},
     * {@code survival_mean} (times x rows), ..., {@code rmst_mean}, ... (names in {@code bart.h}).
     *
     * @param covariates new rows
     * @param rmstHorizon the end of the RMST, or NaN for the last time of the grid
     * @param confLevel the probability of the intervals, such as 0.95
     * @param numThreads the most threads the engine uses
     * @return the results
     */
    public Results predictSurvival(DataTable covariates, double rmstHorizon, double confLevel, int numThreads) {
        return results(covariates, (model, table, out, arena) ->
                (int) Native.WRAPPER_EVENT_CURVES.invokeExact(model, table, rmstHorizon, confLevel, threads(numThreads), out));
    }

    /**
     * {@link #predictSurvival(DataTable, double, double, int)}, with R's warning if asked for.
     *
     * @param covariates new rows
     * @param rmstHorizon the end of the RMST, or NaN for the last time of the grid
     * @param confLevel the probability of the intervals, such as 0.95
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the results
     */
    public Results predictSurvival(DataTable covariates, double rmstHorizon, double confLevel, RunOptions run) {
        warnOfNewData(covariates, run);
        return predictSurvival(covariates, rmstHorizon, confLevel, run.numThreads());
    }

    /**
     * Survival and competing risks: the ratio of the average hazards of an event over two sets of rows at every time of the grid, and of their sums
     * (last): {@code mean}, {@code median}, {@code lower}, {@code upper} (R's {@code bart_machine_hazard_ratio()}).
     *
     * @param newData1 the rows of the numerator
     * @param newData0 the rows of the denominator
     * @param event the type of event, from 1
     * @param confLevel the probability of the intervals, such as 0.95
     * @param numThreads the most threads the engine uses
     * @return the results
     */
    public Results bartMachineHazardRatio(DataTable newData1, DataTable newData0, int event, double confLevel, int numThreads) {
        return use(model -> {
            Results[] result = new Results[1];
            newData1.use((first, arena1) -> newData0.use((second, arena) -> {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.WRAPPER_HAZARD_RATIO.invokeExact(model, first, second, event, confLevel, threads(numThreads), out));
                result[0] = Results.take(out.get(ADDRESS, 0));
            }));
            return result[0];
        });
    }

    /**
     * {@link #bartMachineHazardRatio(DataTable, DataTable, int, double, int)}, with R's warning if asked for.
     *
     * @param newData1 the rows of the numerator
     * @param newData0 the rows of the denominator
     * @param event the type of event, from 1
     * @param confLevel the probability of the intervals, such as 0.95
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the results
     */
    public Results bartMachineHazardRatio(DataTable newData1, DataTable newData0, int event, double confLevel, RunOptions run) {
        warnOfNewData(newData1, run);
        warnOfNewData(newData0, run);
        return bartMachineHazardRatio(newData1, newData0, event, confLevel, run.numThreads());
    }

    /**
     * Recurrent events: the intensity and the expected number of events of new subjects with their histories: the records ({@code record_*};
     * {@code record_subject} and {@code record_time}, the position in the grid of times, from 0),
     * {@code intensity_mean}, ..., {@code cumulative_mean}, ... per record, {@code expected_draws} (subjects x draws), {@code expected_mean}, ...
     * per subject.
     *
     * @param covariates a row per subject
     * @param eventTimes the times of the events of every subject, as for fitting
     * @param endTime the end of the observation of every subject
     * @param confLevel the probability of the intervals, such as 0.95
     * @param numThreads the most threads the engine uses
     * @return the results
     */
    public Results predictRecurrent(DataTable covariates, double[][] eventTimes, double[] endTime, double confLevel, int numThreads) {
        if (eventTimes.length != covariates.rows() || endTime.length != covariates.rows()) {
            throw new IllegalArgumentException("there must be a history and an end time per row of the covariates");
        }
        return results(covariates, (model, table, out, arena) -> (int) Native.WRAPPER_RECURRENT.invokeExact(model, table, offsets(eventTimes, arena),
                flat(eventTimes, arena), arena.allocateFrom(JAVA_DOUBLE, endTime), confLevel, threads(numThreads), out)).shifted(-1, "record_time");
    }

    /**
     * {@link #predictRecurrent(DataTable, double[][], double[], double, int)}, with R's warning if asked for.
     *
     * @param covariates new rows
     * @param eventTimes the times of the events of every subject, as for fitting
     * @param endTime the end of the observation of every subject
     * @param confLevel the probability of the intervals, such as 0.95
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the results
     */
    public Results predictRecurrent(DataTable covariates, double[][] eventTimes, double[] endTime, double confLevel, RunOptions run) {
        warnOfNewData(covariates, run);
        return predictRecurrent(covariates, eventTimes, endTime, confLevel, run.numThreads());
    }

    /**
     * Hurdle: the expected response at new rows ({@code mean}, {@code sd}, {@code lower}, {@code upper}), the predictive interval ({@code pi_lower},
     * {@code pi_upper}), {@code prob_zero}, {@code positive_mean}, and with {@code keepDraws} {@code mean_draws} and {@code predictive_draws} (rows x
     * draws).
     *
     * @param covariates new rows
     * @param confLevel the probability of the intervals, such as 0.95
     * @param seed the seed of the predictive draws, or null for the model's (a fresh one if it has none)
     * @param keepDraws whether to return the draws
     * @param numThreads the most threads the engine uses
     * @return the results
     */
    public Results predictHurdle(DataTable covariates, double confLevel, Integer seed, boolean keepDraws, int numThreads) {
        int threads = threads(numThreads);
        int keep = keepDraws ? 1 : 0;
        return results(covariates, (model, table, out, arena) -> {
            MemorySegment given = seed == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_INT, seed);
            return (int) Native.WRAPPER_HURDLE.invokeExact(model, table, confLevel, given, keep, threads, out);
        });
    }

    /**
     * {@link #predictHurdle(DataTable, double, Integer, boolean, int)}, with R's warning if asked for.
     *
     * @param covariates new rows
     * @param confLevel the probability of the intervals, such as 0.95
     * @param seed the seed of the predictive draws, or null for the model's
     * @param keepDraws whether to return the draws
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the results
     */
    public Results predictHurdle(DataTable covariates, double confLevel, Integer seed, boolean keepDraws, RunOptions run) {
        warnOfNewData(covariates, run);
        return predictHurdle(covariates, confLevel, seed, keepDraws, run.numThreads());
    }

    /**
     * Counts: the expected count at new rows ({@code mean}, {@code sd}, {@code lower}, {@code upper}), the prediction interval of a new count ({@code pi_lower},
     * {@code pi_upper}: whole numbers, from its exact predictive distribution, so it covers at least {@code confLevel}), the probability that it is 0
     * ({@code prob_zero}), and with {@code keepDraws} {@code mean_draws} (rows x draws).
     *
     * @param covariates new rows
     * @param exposure a positive number per row, one number for all, or null for 1 each: the expected count is then the rate
     * @param confLevel the probability of the intervals; R's default is that of the model, {@code summaryValues().scalar("conf_level")}
     * @param keepDraws whether to return the draws
     * @param numThreads the most threads the engine uses
     * @return the results
     */
    public Results predictCount(DataTable covariates, double[] exposure, double confLevel, boolean keepDraws, int numThreads) {
        if (exposure != null && exposure.length != 1 && exposure.length != covariates.rows()) {
            throw new IllegalArgumentException("the exposure has " + exposure.length + " values, the covariates " + covariates.rows() + " rows");
        }
        double[] each = exposure == null || exposure.length != 1 ? exposure : new double[covariates.rows()];
        if (each != exposure) {
            java.util.Arrays.fill(each, exposure[0]);
        }
        int threads = threads(numThreads);
        int keep = keepDraws ? 1 : 0;
        return results(covariates, (model, table, out, arena) -> {
            MemorySegment given = each == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_DOUBLE, each);
            return (int) Native.WRAPPER_COUNT.invokeExact(model, table, given, confLevel, keep, threads, out);
        });
    }

    /**
     * {@link #predictCount(DataTable, double[], double, boolean, int)}, with R's warning if asked for.
     *
     * @param covariates new rows
     * @param exposure a positive number per row, one number for all, or null for 1 each
     * @param confLevel the probability of the intervals
     * @param keepDraws whether to return the draws
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the results
     */
    public Results predictCount(DataTable covariates, double[] exposure, double confLevel, boolean keepDraws, RunOptions run) {
        warnOfNewData(covariates, run);
        return predictCount(covariates, exposure, confLevel, keepDraws, run.numThreads());
    }

    /** Frees the model's memory, after the calls that still use it. Closing it again does nothing. */
    @Override
    public void close() {
        cleanable.clean();
    }

    @Override
    public String toString() {
        return "WrapperModel[" + kind.label() + ", forests " + roles + ", " + numDraws + " draws, " + features.size() + " features]";
    }

    <T> T use(Function<MemorySegment, T> call) {
        handle.enter();
        try {
            return call.apply(handle.model);
        } finally {
            handle.leave();
            Reference.reachabilityFence(this);
        }
    }

    @FunctionalInterface
    private interface ResultsCall {
        int run(MemorySegment model, MemorySegment out, Arena arena) throws Throwable;
    }

    @FunctionalInterface
    private interface TableCall {
        int run(MemorySegment model, MemorySegment table, MemorySegment out, Arena arena) throws Throwable;
    }

    private Results results(ResultsCall call) {
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> call.run(model, out, arena));
                return Results.take(out.get(ADDRESS, 0));
            }
        });
    }

    private Results results(DataTable covariates, TableCall call) {
        return use(model -> {
            Results[] result = new Results[1];
            covariates.use((table, arena) -> {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> call.run(model, table, out, arena));
                result[0] = Results.take(out.get(ADDRESS, 0));
            });
            return result[0];
        });
    }

    private void warnOfNewData(DataTable covariates, RunOptions run) {
        if (run.verbose()) {
            use(model -> {
                covariates.use((table, arena) ->
                        Native.warning((buffer, size) -> (int) Native.WRAPPER_NEW_DATA_WARNING.invokeExact(model, table, buffer, size)));
                return null;
            });
        }
    }

    private static int threads(int numThreads) {
        if (numThreads < 1) {
            throw new IllegalArgumentException("numThreads must be at least 1");
        }
        return numThreads;
    }
}
