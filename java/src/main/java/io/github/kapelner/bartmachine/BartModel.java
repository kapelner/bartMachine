package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_BYTE;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;
import static java.lang.foreign.ValueLayout.JAVA_LONG;

import java.io.IOException;
import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.invoke.MethodHandle;
import java.lang.ref.Cleaner;
import java.lang.ref.Reference;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.function.Function;
import java.util.stream.IntStream;

/**
 * A fitted model: draws from the posterior distribution of a sum of trees. It can be used by several threads at once.
 *
 * <p>{@link #close()} frees its memory, which is outside the Java heap. The garbage collector does so too, but late, as it does not know how large the
 * model is. Predictions are on the scale of the response or, for classification, the probability of the positive class.
 *
 * <p>The methods throw {@link IllegalStateException} after {@link #close()}, {@link IllegalArgumentException} for wrong data or arguments, and
 * {@link BartInterruptedException} if the thread is interrupted. Those without a number of threads use one per processor.
 */
public final class BartModel implements SavedModel {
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
                    Native.FREE.invokeExact(model);
                    return null;
                });
            }
        }
    }

    private final Handle handle;
    private final Cleaner.Cleanable cleanable;
    private final ClassLabels labels;
    private final boolean classification;
    private final int numDraws;
    private final int numTrees;
    private final List<String> features;
    private final List<TrainingColumn> columns;

    /** Takes over the engine's model. */
    private BartModel(MemorySegment model, ClassLabels labels) {
        this.handle = new Handle(model);
        this.cleanable = CLEANER.register(this, handle);
        this.labels = labels == null ? labelsOf(model) : setLabels(model, labels);
        this.classification = Native.get(() -> (int) Native.IS_CLASSIFICATION.invokeExact(model)) != 0;
        this.numDraws = Native.get(() -> (int) Native.NUM_SAMPLES.invokeExact(model));
        this.numTrees = Native.get(() -> (int) Native.NUM_TREES.invokeExact(model));
        List<String> names = new ArrayList<>();
        int numFeatures = Native.get(() -> (int) Native.NUM_FEATURES.invokeExact(model));
        for (int j = 0; j < numFeatures; j++) {
            int at = j;
            names.add(Native.get(() -> Native.string((MemorySegment) Native.FEATURE_NAME.invokeExact(model, at))));
        }
        this.features = List.copyOf(names);
        List<TrainingColumn> found = new ArrayList<>();
        int numColumns = Native.get(() -> (int) Native.NUM_COLUMNS.invokeExact(model));
        for (int j = 0; j < numColumns; j++) {
            int at = j;
            List<String> levels = new ArrayList<>();
            int numLevels = Native.get(() -> (int) Native.COLUMN_NUM_LEVELS.invokeExact(model, at));
            for (int l = 0; l < numLevels; l++) {
                int level = l;
                levels.add(Native.get(() -> Native.string((MemorySegment) Native.COLUMN_LEVEL.invokeExact(model, at, level))));
            }
            found.add(new TrainingColumn(Native.get(() -> Native.string((MemorySegment) Native.COLUMN_NAME.invokeExact(model, at))), List.copyOf(levels)));
        }
        this.columns = List.copyOf(found);
    }

    /** The labels that the engine has, of a file; null if there are none. The engine lists that of the class whose probability is predicted first. */
    private static ClassLabels labelsOf(MemorySegment model) {
        if (Native.get(() -> (int) Native.NUM_LABELS.invokeExact(model)) == 0) {
            return null;
        }
        return new ClassLabels(Native.get(() -> Native.string((MemorySegment) Native.LABEL.invokeExact(model, 1))),
                Native.get(() -> Native.string((MemorySegment) Native.LABEL.invokeExact(model, 0))));
    }

    /** Gives the engine the labels, which it writes into the file; an error if the model has others, or these in the other order. */
    private static ClassLabels setLabels(MemorySegment model, ClassLabels labels) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment names = arena.allocate(ADDRESS, 2);
            names.setAtIndex(ADDRESS, 0, arena.allocateFrom(labels.positive()));
            names.setAtIndex(ADDRESS, 1, arena.allocateFrom(labels.negative()));
            Native.call(() -> (int) Native.SET_LABELS.invokeExact(model, names));
        }
        return labels;
    }

    /** {@link Bart#bartMachine}. */
    static BartModel fit(DataTable data, Response response, BartOptions options) {
        return fit(data, response, options, RunOptions.defaults());
    }

    /** {@link Bart#bartMachine}. */
    static BartModel fit(DataTable data, Response response, BartOptions options, RunOptions run) {
        refuseMulticlass(response);
        MemorySegment[] model = new MemorySegment[1];
        Bart.call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            printFitMessages(table, o, response, run, arena);
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> (int) Native.FIT.invokeExact(table, y, o, run.numThreads(), stub, MemorySegment.NULL, out), progress);
            model[0] = out.get(ADDRESS, 0);
        });
        return completed(model[0], response.classLabels(), run);
    }

    private static void refuseMulticlass(Response response) {
        if (response.isMulticlass()) {
            throw new IllegalArgumentException("the response has " + response.classes().size() + " classes: use Bart.bartMachineMulticlass() or Bart.bartMachineClasses()");
        }
    }

    private static BartModel completed(MemorySegment model, ClassLabels labels, RunOptions run) {
        BartModel built = new BartModel(model, labels);
        built.printTreeIllustrations(run, built);
        return built;
    }

    /** {@link Bart#bartMachineNoWait}. */
    static BartMachineBuild<BartModel> start(DataTable data, Response response, BartOptions options, RunOptions run) {
        run.refuseProgress();
        refuseMulticlass(response);
        MemorySegment[] build = new MemorySegment[1];
        Bart.call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            printFitMessages(table, o, response, run, arena);
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> (int) Native.FIT_START.invokeExact(table, y, o, run.numThreads(), out));
            build[0] = out.get(ADDRESS, 0);
        });
        ClassLabels labels = response.classLabels();
        return new BartMachineBuild<>(build[0], run.verbose(), done -> completed(modelOf(done, Native.BUILD_MODEL), labels, run));
    }

    /** The engine's model of a build that is done. */
    static MemorySegment modelOf(MemorySegment build, MethodHandle get) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> (int) get.invokeExact(build, out));
            return out.get(ADDRESS, 0);
        }
    }

    /** {@link Bart#bartMachineCVNoWait}, and {@link Bart#bartMachineExtendedCVNoWait} where the choice is between kinds. shape: what the caller gets of the result. */
    static <M extends AutoCloseable> BartMachineBuild<M> startCv(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run,
            Function<CvFit<BartModel>, M> shape) {
        run.refuseProgress();
        checkCv(response, cvOptions);
        MemorySegment[] build = new MemorySegment[1];
        Bart.call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment cv = cvOptions.forCall(data.rows(), arena);
            if (cvOptions.needsRegressionCv(response)) {
                MemorySegment noise = cvOptions.noiseForCall(data.rows(), arena);
                build[0] = BartMachineBuild.start(arena, out -> (int) Native.FIT_REGRESSION_CV_START.invokeExact(table, y, o, noise, cv, run.numThreads(), out));
            } else {
                build[0] = BartMachineBuild.start(arena, out -> (int) Native.FIT_CV_START.invokeExact(table, y, o, cv, run.numThreads(), out));
            }
        });
        BartMachineBuild.printCrossValidates(run);
        ClassLabels labels = response.classLabels();
        return new BartMachineBuild<>(build[0], run.verbose(), done -> {
            Results stats = BartMachineBuild.stats(done);
            boolean isExtended = Native.get(() -> (int) Native.BUILD_IS_EXTENDED.invokeExact(done)) != 0;
            return shape.apply(isExtended ? CvFit.of(null, new ExtendedModel(modelOf(done, Native.BUILD_EXTENDED)).illustrated(run), stats)
                    : CvFit.of(completed(modelOf(done, Native.BUILD_MODEL), labels, run), stats));
        });
    }

    /** Draws the trees of a model that was just built to files in the working directory, if {@code run} asks for it. A failure closes the model that would be returned. */
    void printTreeIllustrations(RunOptions run, AutoCloseable built) {
        if (!run.printTreeIllustrations()) {
            return;
        }
        try {
            use(model -> {
                if (run.verbose()) {
                    Native.message((buffer, size) -> (int) Native.TREE_ILLUSTRATIONS_MESSAGE.invokeExact(model, buffer, size));
                }
                Native.call(() -> (int) Native.PRINT_TREE_ILLUSTRATIONS.invokeExact(model, MemorySegment.NULL, MemorySegment.NULL, MemorySegment.NULL));
                return null;
            });
        } catch (RuntimeException e) {
            try {
                built.close();
            } catch (Exception closing) {
                e.addSuppressed(closing);
            }
            throw e;
        }
    }

    private static void checkCv(Response response, CvOptions cvOptions) {
        if (response.isMulticlass()) {
            throw new IllegalArgumentException("the response has " + response.classes().size() + " classes: use Bart.bartMachineMulticlassCV() or Bart.bartMachineClassesCV()");
        }
        if (cvOptions.variancePriorGiven() && response.isClassification()) {
            throw new IllegalArgumentException("variancePriorSd needs a numeric response");
        }
    }

    /** {@link Bart#bartMachineCV}. */
    static CvFit<BartModel> fitCv(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        checkCv(response, cvOptions);
        List<CvFit<BartModel>> result = new ArrayList<>();
        Bart.call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment cv = cvOptions.forCall(data.rows(), arena);
            if (run.verbose()) {
                Native.message((buffer, size) -> (int) Native.CV_MESSAGES.invokeExact(o, cv, MemorySegment.NULL, buffer, size));
            }
            MemorySegment out = arena.allocate(ADDRESS);
            MemorySegment other = arena.allocate(ADDRESS); // where the model is if it is an extended one; else NULL, as arenas give zeros
            MemorySegment stats = arena.allocate(ADDRESS);
            if (cvOptions.needsRegressionCv(response)) {
                MemorySegment noise = cvOptions.noiseForCall(data.rows(), arena);
                Native.call(() -> (int) Native.FIT_REGRESSION_CV.invokeExact(table, y, o, noise, cv, run.numThreads(), stub, MemorySegment.NULL, out, other, stats),
                        progress);
            } else {
                Native.call(() -> (int) Native.FIT_CV.invokeExact(table, y, o, cv, run.numThreads(), stub, MemorySegment.NULL, out, stats), progress);
            }
            MemorySegment found = stats.get(ADDRESS, 0);
            boolean isExtended = other.get(ADDRESS, 0).address() != 0;
            BartModel model;
            ExtendedModel extended;
            Results copied;
            try {
                model = isExtended ? null : new BartModel(out.get(ADDRESS, 0), response.classLabels());
                extended = isExtended ? new ExtendedModel(other.get(ADDRESS, 0)) : null;
                if (run.verbose()) {
                    Native.message((buffer, size) -> (int) Native.CV_MESSAGES.invokeExact(o, cv, found, buffer, size));
                }
            } finally {
                copied = Results.take(found);
            }
            CvFit<BartModel> fit = CvFit.of(model, extended, copied);
            if (run.verbose()) { // R's order: the settings, the chosen one, the messages of its model
                BartOptions.setBest(o, fit.cvStats(), !response.isClassification());
                printFitMessages(table, o, response, run, arena);
            }
            if (isExtended) {
                extended.illustrated(run);
            } else {
                model.printTreeIllustrations(run, model);
            }
            result.add(fit);
        });
        return result.get(0);
    }

    private static void printFitMessages(MemorySegment table, MemorySegment options, Response response, RunOptions run, Arena arena) {
        if (run.verbose()) {
            MemorySegment target = response.isClassification() ? arena.allocateFrom(response.classLabels().positive()) : MemorySegment.NULL;
            Native.message((buffer, size) -> (int) Native.FIT_MESSAGES.invokeExact(table, options, target, 0, buffer, size));
        }
    }

    /**
     * Takes over models that the engine built.
     */
    static BartModel of(MemorySegment model, ClassLabels labels) {
        return new BartModel(model, labels);
    }

    /**
     * Reads a model from the bytes that {@link #toBytes()} gives.
     *
     * @param bytes the content of a file of a model
     * @return the model
     */
    public static BartModel fromBytes(byte[] bytes) {
        return fromBytes(bytes, null);
    }

    private static BartModel fromBytes(byte[] bytes, ClassLabels labels) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment buffer = arena.allocate(Math.max(1, bytes.length));
            MemorySegment.copy(bytes, 0, buffer, JAVA_BYTE, 0, bytes.length);
            MemorySegment out = arena.allocate(ADDRESS);
            long size = bytes.length;
            Native.call(() -> (int) Native.DESERIALIZE.invokeExact(buffer, size, out));
            return new BartModel(out.get(ADDRESS, 0), labels);
        }
    }

    /**
     * Saves the model in a file that the packages for all languages read: version 2 of the model file, or for a classification version 3, which has the names
     * of the classes. It does not hold the training data.
     *
     * @param file the file
     * @throws IOException if the file cannot be written
     */
    @Override
    public void bartMachineSave(Path file) throws IOException {
        Files.write(file, toBytes());
    }

    /**
     * Saves the model in a given version of the model file: 2 (compact trees) or 1 (the layout of bartMachine 2.2, for programs that read only that),
     * which hold no names of classes (give them to {@link #withClassLabels} after loading), or 3 (a classification with them). 0 is the default: the version that
     * holds all of the model. The engine reads all of them.
     *
     * @param file the file
     * @param version 0, 1, 2 or 3
     * @throws IOException if the file cannot be written
     */
    public void bartMachineSave(Path file, int version) throws IOException {
        Files.write(file, toBytes(version));
    }

    /**
     * The content of the file that {@link #bartMachineSave(Path)} writes.
     *
     * @return the bytes
     */
    @Override
    public byte[] toBytes() {
        return serialize((model, buffer, size) -> (int) Native.SERIALIZE.invokeExact(model, buffer, size));
    }

    /**
     * The content of the file that {@link #bartMachineSave(Path, int)} writes.
     *
     * @param version 0, 1, 2 or 3
     * @return the bytes
     */
    public byte[] toBytes(int version) {
        return serialize((model, buffer, size) -> (int) Native.SERIALIZE_VERSION.invokeExact(model, version, buffer, size));
    }

    @FunctionalInterface
    private interface SerializeCall {
        int run(MemorySegment model, MemorySegment buffer, MemorySegment size) throws Throwable;
    }

    private byte[] serialize(SerializeCall call) {
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment size = arena.allocate(JAVA_LONG);
                Native.call(() -> call.run(model, MemorySegment.NULL, size));
                MemorySegment buffer = arena.allocate(checkedSize(size.get(JAVA_LONG, 0), 1));
                Native.call(() -> call.run(model, buffer, size));
                return buffer.toArray(JAVA_BYTE);
            }
        });
    }

    /**
     * Which kind of model it is.
     *
     * @return {@link ModelKind#REGRESSION} or {@link ModelKind#CLASSIFICATION}
     */
    @Override
    public ModelKind kind() {
        return classification ? ModelKind.CLASSIFICATION : ModelKind.REGRESSION;
    }

    /**
     * A copy of the model that knows the names of its classes, for one from a file without them (of bartMachine 2.2, or of version 1 or 2). This model is not
     * changed and is closed on its own.
     *
     * @param labels the names; the positive one is the class whose probability the model predicts
     * @return the copy
     * @throws IllegalArgumentException if the model has other names, or these in the other order
     */
    public BartModel withClassLabels(ClassLabels labels) {
        Objects.requireNonNull(labels);
        if (!classification) {
            throw new IllegalArgumentException("a regression model has no classes");
        }
        return fromBytes(toBytes(), labels);
    }

    /**
     * Whether the model is one for classification.
     *
     * @return false for regression
     */
    public boolean isClassification() {
        return classification;
    }

    /**
     * The names of the classes, or null for regression or a model from a file without them.
     *
     * @return the names
     */
    public ClassLabels classLabels() {
        return labels;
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
     * The number of trees in each draw.
     *
     * @return the number of trees
     */
    public int numTrees() {
        return numTrees;
    }

    /**
     * The features that the trees split on: the columns of numbers, an indicator for every level of a factor, such as {@code region_north}, and, if asked
     * for, indicators of missing values, such as {@code M_age}.
     *
     * @return their names, in order
     */
    public List<String> featureNames() {
        return features;
    }

    /**
     * The columns of the data that the model was built with, which new data need too.
     *
     * @return the columns, in order
     */
    public List<TrainingColumn> trainingColumns() {
        return columns;
    }

    /**
     * The posterior mean at every row.
     *
     * @param data new data
     * @return a value per row
     */
    public double[] predict(DataTable data) {
        return predict(data, RunOptions.defaults().numThreads());
    }

    /**
     * The posterior mean at every row.
     *
     * @param data new data
     * @param numThreads the most threads the engine uses
     * @return a value per row
     */
    public double[] predict(DataTable data, int numThreads) {
        return results(data, 1, (model, table, arena, out) ->
                (int) Native.PREDICT.invokeExact(model, table, threads(numThreads), out));
    }

    /**
     * The posterior mean at every row.
     *
     * @param data new data
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return a value per row
     */
    public double[] predict(DataTable data, RunOptions run) {
        warnOfNewData(data, run);
        return predict(data, run.numThreads());
    }

    /**
     * The mean, the median or the mode of the posterior draws at every row of a regression (R's {@code summarize_posterior_via}); classification takes only the mean.
     *
     * @param data new data
     * @param summarizePosteriorVia what is given of the draws
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return a value per row
     */
    public double[] predict(DataTable data, SummarizePosteriorVia summarizePosteriorVia, RunOptions run) {
        warnOfNewData(data, run);
        int via = summarizePosteriorVia.ordinal();
        return results(data, 1, (model, table, arena, out) ->
                (int) Native.PREDICT_VIA.invokeExact(model, table, via, run.numThreads(), out));
    }

    private void warnOfNewData(DataTable data, RunOptions run) {
        if (run.verbose()) {
            use(model -> {
                data.use((table, arena) ->
                        Native.warning((buffer, size) -> (int) Native.NEW_DATA_WARNING.invokeExact(model, table, buffer, size)));
                return null;
            });
        }
    }

    /**
     * The class of every row: the positive one if its probability is above {@code probRuleClass}.
     *
     * @param data new data
     * @param probRuleClass between 0 and 1, such as 0.5 (R's {@code prob_rule_class})
     * @return the name of a class per row
     */
    public String[] predictClass(DataTable data, double probRuleClass) {
        return predictClass(data, probRuleClass, RunOptions.defaults());
    }

    /**
     * The class of every row: the positive one if its probability is above {@code probRuleClass}.
     *
     * @param data new data
     * @param probRuleClass between 0 and 1, such as 0.5 (R's {@code prob_rule_class})
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the name of a class per row
     */
    public String[] predictClass(DataTable data, double probRuleClass, RunOptions run) {
        requireLabels();
        return classesOf(predict(data, run), probRuleClass);
    }

    private void requireLabels() {
        if (!classification) {
            throw new IllegalStateException("a regression model has no classes");
        }
        if (labels == null) {
            throw new IllegalStateException("the file of the model has no names of its classes: see withClassLabels()");
        }
    }

    private String[] classesOf(double[] p, double probRuleClass) {
        return Arrays.stream(p).mapToObj(v -> v > probRuleClass ? labels.positive() : labels.negative()).toArray(String[]::new);
    }

    /**
     * R's {@code bart_predict_for_test_data()} of a regression: the predictions of new data and their errors.
     *
     * @param newData new data
     * @param newY their response
     * @return {@code yHat} and {@code regressionErrors}
     */
    public TestPredictions bartPredictForTestData(DataTable newData, double[] newY) {
        return bartPredictForTestData(newData, newY, RunOptions.defaults());
    }

    /**
     * R's {@code bart_predict_for_test_data()} of a regression: the predictions of new data and their errors.
     *
     * @param newData new data
     * @param newY their response
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return {@code yHat} and {@code regressionErrors}
     */
    public TestPredictions bartPredictForTestData(DataTable newData, double[] newY, RunOptions run) {
        return bartPredictForTestData(newData, newY, SummarizePosteriorVia.MEAN, run);
    }

    /**
     * The same with the mean, the median or the mode of the posterior draws as the predictions. The errors are those of these predictions.
     *
     * @param newData new data
     * @param newY their response
     * @param summarizePosteriorVia what the predictions are of the draws
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return {@code yHat} and {@code regressionErrors}
     */
    public TestPredictions bartPredictForTestData(DataTable newData, double[] newY, SummarizePosteriorVia summarizePosteriorVia, RunOptions run) {
        if (classification) {
            throw new IllegalArgumentException("the response of a classification model is an array of labels");
        }
        double[] yHat = predict(newData, summarizePosteriorVia, run);
        RegressionErrors errors = Bart.regressionErrors(newY, yHat);
        double[] e = IntStream.range(0, yHat.length).mapToDouble(i -> newY[i] - yHat[i]).toArray();
        return new TestPredictions(yHat, null, null, e, errors, null);
    }

    /**
     * R's {@code bart_predict_for_test_data()} of a classification: the predictions of new data and their errors, with the positive class predicted where its
     * probability is above 0.5.
     *
     * @param newData new data
     * @param newY their classes
     * @return {@code yHatLabels}, {@code pHat} and {@code classificationErrors}
     */
    public TestPredictions bartPredictForTestData(DataTable newData, String[] newY) {
        return bartPredictForTestData(newData, newY, 0.5, RunOptions.defaults());
    }

    /**
     * R's {@code bart_predict_for_test_data()} of a classification: the predictions of new data and their errors.
     *
     * @param newData new data
     * @param newY their classes, by the names of {@link #classLabels()}
     * @param probRuleClass the positive class is predicted where its probability is above this, such as 0.5
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return {@code yHatLabels}, {@code pHat} and {@code classificationErrors}
     */
    public TestPredictions bartPredictForTestData(DataTable newData, String[] newY, double probRuleClass, RunOptions run) {
        requireLabels();
        checkClasses(newY, List.of(labels.positive(), labels.negative()));
        double[] pHat = predict(newData, run);
        double[] y = Arrays.stream(newY).mapToDouble(label -> label.equals(labels.positive()) ? 1 : 0).toArray();
        return new TestPredictions(null, classesOf(pHat, probRuleClass), pHat, null, null, Bart.classificationErrors(y, pHat, probRuleClass));
    }

    static void checkClasses(String[] newY, List<String> classes) {
        List<String> others = Arrays.stream(newY).map(String::valueOf).filter(label -> !classes.contains(label)).distinct().toList();
        if (!others.isEmpty()) {
            throw new IllegalArgumentException("new_y has levels the model was not trained on: " + String.join(", ", others) + ". Drop those rows.");
        }
    }

    /**
     * Every posterior draw at every row.
     *
     * @param data new data
     * @return a row per row of the data and a column per draw
     */
    public Matrix bartMachineGetPosterior(DataTable data) {
        return bartMachineGetPosterior(data, RunOptions.defaults().numThreads());
    }

    /**
     * Every posterior draw at every row.
     *
     * @param data new data
     * @param numThreads the most threads the engine uses
     * @return a row per row of the data and a column per draw
     */
    public Matrix bartMachineGetPosterior(DataTable data, int numThreads) {
        double[] out = results(data, numDraws, (model, table, arena, to) ->
                (int) Native.POSTERIOR.invokeExact(model, table, threads(numThreads), to));
        return new Matrix(data.rows(), numDraws, out);
    }

    /**
     * Every posterior draw at every row.
     *
     * @param data new data
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return a row per row of the data and a column per draw
     */
    public Matrix bartMachineGetPosterior(DataTable data, RunOptions run) {
        warnOfNewData(data, run);
        return bartMachineGetPosterior(data, run.numThreads());
    }

    /**
     * Central intervals for the expected response (or the probability), which say how well the model knows it.
     *
     * @param data new data
     * @param confLevel the probability of each interval, such as 0.95
     * @return an interval per row
     */
    public Intervals calcCredibleIntervals(DataTable data, double confLevel) {
        return calcCredibleIntervals(data, confLevel, RunOptions.defaults().numThreads());
    }

    /**
     * Central intervals for the expected response (or the probability), which say how well the model knows it.
     *
     * @param data new data
     * @param confLevel the probability of each interval, such as 0.95
     * @param numThreads the most threads the engine uses
     * @return an interval per row
     */
    public Intervals calcCredibleIntervals(DataTable data, double confLevel, int numThreads) {
        return intervals(data, (model, table, arena, out) ->
                (int) Native.CREDIBLE_INTERVALS.invokeExact(model, table, confLevel, threads(numThreads), out));
    }

    /**
     * Central intervals for the expected response (or the probability), which say how well the model knows it.
     *
     * @param data new data
     * @param confLevel the probability of each interval, such as 0.95
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return an interval per row
     */
    public Intervals calcCredibleIntervals(DataTable data, double confLevel, RunOptions run) {
        warnOfNewData(data, run);
        return calcCredibleIntervals(data, confLevel, run.numThreads());
    }

    /**
     * Central intervals for a new response, with its noise: the exact quantiles of the posterior predictive distribution. Regression only.
     *
     * @param data new data
     * @param confLevel the probability of each interval, such as 0.95
     * @return an interval per row
     */
    public Intervals calcPredictionIntervals(DataTable data, double confLevel) {
        return calcPredictionIntervals(data, confLevel, 0, RunOptions.defaults().numThreads());
    }

    /**
     * Central intervals for a new response, with its noise. Regression only.
     *
     * @param data new data
     * @param confLevel the probability of each interval, such as 0.95
     * @param numDrawsPerRow 0 for exact quantiles, else the number of simulated responses per row whose quantiles are taken
     * @param numThreads the most threads the engine uses
     * @return an interval per row
     */
    public Intervals calcPredictionIntervals(DataTable data, double confLevel, int numDrawsPerRow, int numThreads) {
        return intervals(data, (model, table, arena, out) ->
                (int) Native.PREDICTION_INTERVALS.invokeExact(model, table, confLevel, numDrawsPerRow, threads(numThreads), out));
    }

    /**
     * Central intervals for a new response, with its noise. Regression only.
     *
     * @param data new data
     * @param confLevel the probability of each interval, such as 0.95
     * @param numDrawsPerRow 0 for exact quantiles, else the number of simulated responses per row whose quantiles are taken
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return an interval per row
     */
    public Intervals calcPredictionIntervals(DataTable data, double confLevel, int numDrawsPerRow, RunOptions run) {
        warnOfNewData(data, run);
        return calcPredictionIntervals(data, confLevel, numDrawsPerRow, run.numThreads());
    }

    /**
     * R's {@code pd_plot()}: the partial dependence of the response on a feature, with its 95% credible band in the figure.
     *
     * @param data the data to average over, such as the training data
     * @param j one of {@link #featureNames()}
     * @param values the values of the feature
     * @return the averages and the figure
     */
    public PartialDependence pdPlot(DataTable data, String j, double[] values) {
        return pdPlot(data, j, values, 0.95, true, RunOptions.defaults().numThreads());
    }

    /**
     * R's {@code pd_plot()}: the partial dependence of the response on a feature, the average prediction over the rows of the data when the feature has each
     * of the values in all rows. For classification it is on the probit scale.
     *
     * @param data the data to average over, such as the training data
     * @param j one of {@link #featureNames()}
     * @param values the values of the feature
     * @param confLevel the probability of the credible band in the figure, such as 0.95
     * @param plot whether the result has the figure
     * @param numThreads the most threads the engine uses
     * @return the averages and, with {@code plot}, the figure (else null)
     */
    public PartialDependence pdPlot(DataTable data, String j, double[] values, double confLevel, boolean plot, int numThreads) {
        Matrix averages = averages(data, j, values, numThreads);
        return new PartialDependence(values.clone(), averages, plot ? Plots.partialDependence(values, averages, confLevel, j, classification) : null);
    }

    /** A row per value and a column per posterior draw. */
    private Matrix averages(DataTable data, String j, double[] values, int numThreads) {
        int at = features.indexOf(j);
        if (at < 0) {
            throw new IllegalArgumentException("the model has no feature \"" + j + "\"; it has " + features);
        }
        double[] out = resultsOf(data, checkedSize(values.length, numDraws), (model, table, arena, to) ->
                (int) Native.PARTIAL_DEPENDENCE.invokeExact(model, table, at, arena.allocateFrom(JAVA_DOUBLE, values), values.length,
                        threads(numThreads), to));
        return new Matrix(values.length, numDraws, out);
    }

    /**
     * The draws of the error variance. Regression only.
     *
     * @return a value per draw
     */
    public double[] getSigsqs() {
        return numbers(numDraws, (model, out) -> (int) Native.SIGSQS.invokeExact(model, out));
    }

    /**
     * The number of splits on every feature in every draw.
     *
     * @return {@code counts[draw][feature]}
     */
    public int[][] getVarCountsOverChain() {
        return counts(numDraws, features.size(), (model, out) -> (int) Native.SPLIT_COUNTS.invokeExact(model, out));
    }

    /**
     * The number of splits on every feature in every draw, or the number of trees that split on it (R's {@code get_var_counts_over_chain()}).
     *
     * @param type whether to count the splits on a feature or the trees that split on it (R's {@code type})
     * @return {@code counts[draw][feature]}
     */
    public int[][] getVarCountsOverChain(CountType type) {
        return counts(numDraws, features.size(), (model, out) -> (int) Native.INCLUSION_COUNTS.invokeExact(model, type.ordinal(), out));
    }

    /**
     * The share of every feature among all splits: a measure of how much the model uses it.
     *
     * @return a share per feature
     */
    public double[] getVarPropsOverChain() {
        return getVarPropsOverChain(CountType.SPLITS);
    }

    /**
     * The share of every feature in the sum of the counts of {@link #getVarCountsOverChain(CountType)} (R's {@code get_var_props_over_chain()}).
     *
     * @param type whether to count the splits on a feature or the trees that split on it (R's {@code type})
     * @return a share per feature
     */
    public double[] getVarPropsOverChain(CountType type) {
        return numbers(features.size(), (model, out) -> (int) Native.INCLUSION_SHARES.invokeExact(model, type.ordinal(), out));
    }

    /**
     * The posterior means of the split probabilities of the sparse prior (R's {@code split_probs}).
     *
     * @return a probability per feature
     * @throws IllegalArgumentException if the model has none: it was built with {@code sparse(false)}, or loaded from a file, which does not keep them
     */
    public double[] splitProbabilities() {
        return numbers(features.size(), (model, out) -> (int) Native.SPLIT_PROBABILITIES.invokeExact(model, out));
    }

    /**
     * The concentration of the Dirichlet distribution of the split probabilities after every iteration of every chain, the burn-in included (R's
     * {@code split_concentrations}).
     *
     * @return a row per iteration, from the start (row 0), and a column per chain
     * @throws IllegalArgumentException if the model has none, as for {@link #splitProbabilities}
     */
    public Matrix splitConcentrations() {
        return record((model, out) -> (int) Native.SPLIT_CONCENTRATIONS.invokeExact(model, out));
    }

    /**
     * How many trees split on one feature below a split on another, over all draws.
     *
     * @return {@code counts[i][j]} for features {@code i <= j}; 0 below the diagonal
     */
    public int[][] interactionCounts() {
        return counts(features.size(), features.size(), (model, out) -> (int) Native.INTERACTION_COUNTS.invokeExact(model, out));
    }

    /**
     * How well the chains mixed.
     *
     * @return the diagnostics of sigma^2 or, for classification, of the number of leaves
     */
    public Convergence convergence() {
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(JAVA_DOUBLE, 3);
                Native.call(() -> (int) Native.CONVERGENCE.invokeExact(model, out));
                return new Convergence(out.getAtIndex(JAVA_DOUBLE, 0), out.getAtIndex(JAVA_DOUBLE, 1), out.getAtIndex(JAVA_DOUBLE, 2));
            }
        });
    }

    /**
     * The text R's {@code summary()} and {@code print()} show for the model, line for line: the settings, the size of the training data, how long
     * the build took, sigma^2, the largest split R-hat of f(x) at 50 training rows and, for a model of {@link Bart#bartMachineClasses}, how well it fits its training data (for
     * classification the confusion matrix at probability 0.5). A model that was loaded does not keep its training data, so its text says so, as in R.
     * {@link #toString()} stays one line.
     *
     * @return the text, ending in a newline
     */
    public String summary() {
        return summary(labels, 0.5);
    }

    /**
     * The text of {@link #summary()}, with the names of the classes and the probability above which the confusion matrix predicts the positive
     * class (R's {@code prob_rule_class}).
     *
     * @param labels the names of the classes, or null: those the model knows, else "1" and "0"; ignored for regression
     * @param probRuleClass the cut-off probability, in (0, 1)
     * @return the text, ending in a newline
     */
    public String summary(ClassLabels labels, double probRuleClass) {
        ClassLabels names = labels != null ? labels : this.labels;
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment one = names == null || !classification ? MemorySegment.NULL : arena.allocateFrom(names.positive());
                MemorySegment zero = names == null || !classification ? MemorySegment.NULL : arena.allocateFrom(names.negative());
                MemorySegment size = arena.allocate(JAVA_LONG);
                Native.call(() -> (int) Native.SUMMARY.invokeExact(model, one, zero, probRuleClass, MemorySegment.NULL, size));
                MemorySegment buffer = arena.allocate(checkedSize(size.get(JAVA_LONG, 0), 1));
                Native.call(() -> (int) Native.SUMMARY.invokeExact(model, one, zero, probRuleClass, buffer, size));
                return new String(buffer.asSlice(0, size.get(JAVA_LONG, 0) - 1).toArray(JAVA_BYTE), StandardCharsets.UTF_8);
            }
        });
    }

    /**
     * The text of {@link #summary()} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param test rows that the model was not fitted to, and their responses
     * @return the text, ending in a newline
     */
    public String summary(HeldOutData test) {
        return summary(labels, 0.5, test, RunOptions.defaults());
    }

    /**
     * The text of {@link #summary(ClassLabels, double)} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param labels the names of the classes, or null: those the model knows; ignored for regression
     * @param probRuleClass the positive class is predicted where its probability is above this, such as 0.5
     * @param test rows that the model was not fitted to, and their responses
     * @param run the number of threads
     * @return the text, ending in a newline
     */
    public String summary(ClassLabels labels, double probRuleClass, HeldOutData test, RunOptions run) {
        ClassLabels names = labels != null ? labels : this.labels;
        return use(model -> test.in(summary(names, probRuleClass), classesFromNegative(names), false, (table, y, out) ->
                (int) Native.HELD_OUT_ERRORS.invokeExact(model, table, y, probRuleClass, run.numThreads(), out)));
    }

    /** The classes with codes 0 and 1; null for a regression. */
    private List<String> classesFromNegative(ClassLabels names) {
        if (!classification) {
            return null;
        }
        if (names == null) {
            requireLabels();
        }
        return List.of(names.negative(), names.positive());
    }

    /**
     * The number of rows of the training data, for a model of {@link Bart#bartMachineClasses}; 0 for a model that was loaded.
     *
     * @return the number of rows
     */
    public int numRows() {
        return use(model -> Native.get(() -> (int) Native.NUM_ROWS.invokeExact(model)));
    }

    /**
     * R's {@code bart_machine_convergence_diagnostics()} without f(x): sigma^2, k and the number of leaves. For a model that was loaded, which
     * has the kept draws only, as in R.
     *
     * @return the diagnostics and R's text
     */
    public ConvergenceDiagnostics bartMachineConvergenceDiagnostics() {
        return bartMachineConvergenceDiagnostics(null, new ConvergenceOptions(0, null, 1.01, 0.1, 0.5, 1.96, 10), 1);
    }

    /**
     * R's {@code bart_machine_convergence_diagnostics()} with its defaults: also f(x) at 50 evenly spaced training rows.
     *
     * @param training the data the model was fitted to (a model does not keep them)
     * @return the diagnostics and R's text
     */
    public ConvergenceDiagnostics bartMachineConvergenceDiagnostics(DataTable training) {
        return bartMachineConvergenceDiagnostics(training, ConvergenceOptions.defaults(), RunOptions.defaults().numThreads());
    }

    /**
     * R's {@code bart_machine_convergence_diagnostics()} and its {@code print()}.
     * R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to
     * 1.8 in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones.
     * Worry if the predictions, or their error out of sample, change from seed to seed; then use more chains or
     * draws.
     *
     * @param training the data the model was fitted to, or null when f(x) is not checked ({@code numRows} 0)
     * @param options the rows, thresholds and Geweke fractions
     * @param numThreads the most threads the engine uses
     * @return the diagnostics and R's text
     */
    public ConvergenceDiagnostics bartMachineConvergenceDiagnostics(DataTable training, ConvergenceOptions options, int numThreads) {
        int threads = threads(numThreads);
        return use(model -> ConvergenceDiagnostics.of(training, options, (table, numRows, rows, out) ->
                (int) Native.CONVERGENCE_DIAGNOSTICS.invokeExact(model, table, numRows, rows, options.rhatThreshold(), options.gewekeFrac1(),
                        options.gewekeFrac2(), options.gewekeZThreshold(), threads, out), (results, buffer, size) ->
                (int) Native.CONVERGENCE_TEXT.invokeExact(results, options.maxRowsShown(), buffer, size)));
    }

    /**
     * The leaf that every row reaches in every tree of every posterior draw, by its position in the tree (the {@code node} column of
     * {@link #extractRawNodeData}), from 0 for the root.
     *
     * @param data rows with the model's columns
     * @return {@code rows x numDraws x numTrees} numbers, the leaf of row i, draw g and tree m at {@code i + rows * (g + numDraws * m)}
     */
    public int[] leaves(DataTable data) {
        int size = checkedSize((long) data.rows() * numDraws, numTrees);
        return use(model -> {
            int[][] result = new int[1][];
            data.use((table, arena) -> {
                MemorySegment out = arena.allocate(JAVA_INT, Math.max(1, size));
                Native.call(() -> (int) Native.LEAVES.invokeExact(model, table, out));
                result[0] = out.asSlice(0, (long) size * Integer.BYTES).toArray(JAVA_INT);
            });
            return result[0];
        });
    }

    /**
     * R's {@code node_prediction_training_data_indices()}: whether a row of new data and a training row reach the same leaf of each tree of each
     * draw. {@link #leaves} gives the same in far less memory.
     *
     * @param training the data the model was fitted to
     * @param newData other rows with the model's columns, or null for the training rows
     * @return {@code nStar x numDraws x numTrees x n} flags (1 or 0), that of row s of the new data, draw g, tree m and training row i at
     *         {@code s + nStar * (g + numDraws * (m + numTrees * i))}
     */
    public byte[] nodePredictionTrainingDataIndices(DataTable training, DataTable newData) {
        int nStar = newData == null ? training.rows() : newData.rows();
        int size = checkedSize((long) nStar * numDraws * numTrees, training.rows());
        return use(model -> {
            byte[][] result = new byte[1][];
            training.use((table, arena) -> {
                MemorySegment out = arena.allocate(Math.max(1, size));
                if (newData == null) {
                    Native.call(() -> (int) Native.SAME_LEAF.invokeExact(model, table, MemorySegment.NULL, out));
                } else {
                    newData.use((other, inner) -> Native.call(() -> (int) Native.SAME_LEAF.invokeExact(model, table, other, out)));
                }
                result[0] = out.asSlice(0, size).toArray(JAVA_BYTE);
            });
            return result[0];
        });
    }

    /**
     * R's {@code get_projection_weights()}: for each row of new data, the weight of each training row in its prediction, averaged over the draws
     * (the sum over the trees of 1 / (numTrees x the training rows in the leaf) for the training rows in the leaf).
     *
     * @param training the data the model was fitted to
     * @param newData other rows with the model's columns, or null for the training rows
     * @param numThreads the most threads the engine uses
     * @return a row per row of the new data and a column per training row
     */
    public Matrix getProjectionWeights(DataTable training, DataTable newData, int numThreads) {
        return getProjectionWeights(training, null, newData, numThreads);
    }

    /**
     * R's {@code get_projection_weights()}, with {@code regression_kludge = TRUE} if the response is given: the weights are then multiplied by the slope of
     * the least-squares line of the predictions at the new data on the averages of the response with these weights (regression only).
     *
     * @param training the data the model was fitted to
     * @param y their response to scale the weights by, or null not to
     * @param newData other rows with the model's columns, or null for the training rows
     * @param numThreads the most threads the engine uses
     * @return a row per row of the new data and a column per training row
     */
    public Matrix getProjectionWeights(DataTable training, double[] y, DataTable newData, int numThreads) {
        if (y != null && y.length != training.rows()) {
            throw new IllegalArgumentException("y has " + y.length + " values, the training data " + training.rows() + " rows");
        }
        int threads = threads(numThreads);
        int nStar = newData == null ? training.rows() : newData.rows();
        int size = checkedSize(nStar, training.rows());
        return use(model -> {
            double[][] result = new double[1][];
            training.use((table, arena) -> {
                MemorySegment response = y == null ? null : arena.allocateFrom(JAVA_DOUBLE, y);
                MemorySegment out = arena.allocate(JAVA_DOUBLE, Math.max(1, size));
                DataTable.Use weigh = (other, inner) -> {
                    if (response == null) {
                        Native.call(() -> (int) Native.PROJECTION_WEIGHTS.invokeExact(model, table, other, threads, out));
                    } else {
                        Native.call(() -> (int) Native.SCALED_PROJECTION_WEIGHTS.invokeExact(model, table, response, other, threads, out));
                    }
                };
                if (newData == null) {
                    weigh.run(MemorySegment.NULL, arena);
                } else {
                    newData.use(weigh);
                }
                result[0] = out.asSlice(0, (long) size * Double.BYTES).toArray(JAVA_DOUBLE);
            });
            return new Matrix(nStar, training.rows(), result[0]);
        });
    }

    /**
     * R's {@code extract_raw_node_data()} of one posterior draw as a table: a row per node of every tree, the trees in their order and the nodes of
     * a tree root first. The columns, one number per node (NaN for none): {@code tree}, {@code node} (the position in the tree, 0 for the root),
     * {@code depth}, {@code is_leaf}, {@code left} (the left daughter; the right one is next), {@code split_feature} (0-based, as
     * {@link #featureNames()}), {@code split_value}, {@code missing_right}, {@code leaf_value} (on the scale of the trees), {@code num_records},
     * {@code y_avg} (with {@link BartOptions.Builder#keepLeafYAvg}), {@code posterior_mean} and {@code posterior_variance} of a leaf value (need the
     * training data, the mean also {@code y_avg}; NaN for a loaded model). Trees, nodes, daughters and features are numbered from 0, as every
     * index of this package; {@code depth} counts from 0 at the root.
     *
     * @param training the data the model was fitted to, or null (no numbers of records, no posterior moments)
     * @param g the posterior draw, from 0 (R counts its {@code g} from 1)
     * @return the table
     */
    public Results extractRawNodeData(DataTable training, int g) {
        return use(model -> {
            Results[] result = new Results[1];
            DataTable.Use run = (table, arena) -> {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.NODE_TABLE.invokeExact(model, table, g, out));
                result[0] = Results.take(out.get(ADDRESS, 0));
            };
            if (training == null) {
                try (Arena arena = Arena.ofConfined()) {
                    run.run(MemorySegment.NULL, arena);
                }
            } else {
                training.use(run);
            }
            return result[0];
        });
    }

    /**
     * R's {@code check_assumption_homoskedasticity()}: tests whether the noise has the same variance everywhere. {@code breusch_pagan} sees a variance
     * that changes linearly with the predictors, {@code white} one that changes with the mean, and {@code bart}, a permutation test of a BART model of
     * the squared residuals, one that depends on the predictors in any way. The result has R's plot, the residuals against the
     * fitted values, unless {@link HomoskedasticityOptions#withPlot} turns it off. If a test rejects, {@link ExtendedOptions.Builder#heteroskedastic} may give better intervals.
     *
     * <p>Only for a regression that was fitted in this program, not for one that was loaded.
     *
     * @param training the data the model was fitted to
     * @param options the tests and their settings
     * @param run the number of threads and the progress function
     * @return the tests and the residuals
     */
    public AssumptionChecks checkAssumptionHomoskedasticity(DataTable training, HomoskedasticityOptions options, RunOptions run) {
        int folds = options.residuals().equals("out_of_fold") ? options.kFolds() : 0;
        AssumptionChecks checks = use(model -> {
            AssumptionChecks[] result = new AssumptionChecks[1];
            training.use((table, arena) -> {
                MemorySegment tests = AssumptionChecks.codes(options.tests(), arena);
                MemorySegment seed = AssumptionChecks.seed(options.seed(), arena);
                Native.ProgressCall progress = Native.ProgressCall.of(run);
                MemorySegment stub = Native.ProgressCall.stub(progress, arena);
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.CHECK_HOMOSKEDASTICITY.invokeExact(model, table, tests, options.tests().size(), folds,
                        options.numPermutations(), options.numTrees(), seed, run.numThreads(), stub, MemorySegment.NULL, out), progress);
                result[0] = AssumptionChecks.of(Results.take(out.get(ADDRESS, 0)));
            });
            return result[0];
        });
        return options.plot() ? checks.withResidualPlot(options.heteroPlot().equals("yhats")) : checks;
    }

    /**
     * R's {@code check_assumption_independence()}: tests whether the noise of different rows is independent, along an order of the rows, groups of them or
     * their places. If a test rejects: for groups, fit with {@link ExtendedOptions.Builder#randomIntercepts}; for an order or places, add them to the
     * predictors.
     *
     * <p>Only for a regression that was fitted in this program, not for one that was loaded.
     *
     * @param options the structures, the tests and their settings
     * @param run the number of threads and the progress function
     * @return the tests and the residuals
     */
    public AssumptionChecks checkAssumptionIndependence(IndependenceOptions options, RunOptions run) {
        return use(model -> {
            int n = numRows();
            sameRows("the order", options.order == null ? n : options.order.length, n);
            sameRows("the groups", options.groups == null ? n : options.groups.length, n);
            sameRows("the coordinates", options.coordinates == null ? n : options.coordinates.rows(), n);
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment order = options.order == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_DOUBLE, options.order);
                MemorySegment groups = options.groups == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_INT, options.groups);
                MemorySegment at = options.coordinates == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_DOUBLE, options.coordinates.toArray());
                int numCoordinates = options.coordinates == null ? 0 : options.coordinates.columns();
                MemorySegment tests = AssumptionChecks.codes(options.tests, arena);
                MemorySegment seed = AssumptionChecks.seed(options.seed, arena);
                Native.ProgressCall progress = Native.ProgressCall.of(run);
                MemorySegment stub = Native.ProgressCall.stub(progress, arena);
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.CHECK_INDEPENDENCE.invokeExact(model, order, groups, at, numCoordinates, tests, options.tests.size(),
                        options.maxLag, options.kNeighbors, options.numPermutations, options.bartPermutations, options.numTrees, seed, run.numThreads(),
                        stub, MemorySegment.NULL, out), progress);
                return AssumptionChecks.of(Results.take(out.get(ADDRESS, 0)));
            }
        });
    }

    /** n is 0 for a loaded model, which the engine refuses with its reason. */
    private static void sameRows(String what, int length, int n) {
        if (n > 0 && length != n) {
            throw new IllegalArgumentException(what + " must have a value per training row, " + n + ", not " + length);
        }
    }

    /**
     * R's {@code check_assumption_error_normality()}: the Shapiro-Wilk test of the residuals and the t-test of their mean being zero, with R's
     * plot, the normal QQ plot of the residuals. Only for a regression that was fitted in this program.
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
        AssumptionChecks checks = AssumptionChecks.of(results((model, out) -> (int) Native.CHECK_ERROR_NORMALITY.invokeExact(model, out)));
        return plot ? checks.with(Plots.checkAssumptionErrorNormality(checks.residuals())) : checks;
    }

    /**
     * The list that R's {@code summary()} returns, unrounded, for a class rule at probability 0.5.
     *
     * @return the numbers behind {@link #summary()}
     */
    public SummaryValues summaryValues() {
        return summaryValues(0.5);
    }

    /**
     * The list that R's {@code summary()} returns, unrounded.
     *
     * @param probRuleClass classification: the probability above which the positive class is predicted
     * @return the numbers behind {@link #summary(ClassLabels, double)}
     */
    public SummaryValues summaryValues(double probRuleClass) {
        return SummaryValues.of(classification ? "classification" : "regression",
                results((model, out) -> (int) Native.SUMMARY_VALUES.invokeExact(model, probRuleClass, out)));
    }

    /**
     * The list of {@link #summaryValues()} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param test rows that the model was not fitted to, and their responses
     * @return the numbers behind {@link #summary(HeldOutData)}
     */
    public SummaryValues summaryValues(HeldOutData test) {
        return summaryValues(0.5, test, RunOptions.defaults());
    }

    /**
     * The list of {@link #summaryValues(double)} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param probRuleClass classification: the probability above which the positive class is predicted
     * @param test rows that the model was not fitted to, and their responses
     * @param run the number of threads
     * @return the numbers behind {@link #summary(ClassLabels, double, HeldOutData, RunOptions)}
     */
    public SummaryValues summaryValues(double probRuleClass, HeldOutData test, RunOptions run) {
        return summaryValues(probRuleClass).with(use(model -> test.values(classesFromNegative(labels), false, (table, y, out) ->
                (int) Native.HELD_OUT_ERRORS.invokeExact(model, table, y, probRuleClass, run.numThreads(), out))));
    }

    /**
     * R's {@code generics::glance()}: the size, fit and convergence of the model in one row.
     *
     * @return the row
     */
    public Glance glance() {
        return summaryValues().glance();
    }

    /**
     * R's {@code generics::tidy()} by the splits: how much the trees use every feature, the most used first.
     *
     * @return a row per feature
     */
    public List<FeatureUse> tidy() {
        return tidy(CountType.SPLITS);
    }

    /**
     * R's {@code generics::tidy()}: how much the trees use every feature, the most used first.
     *
     * @param type whether to count the splits on a feature or the trees that split on it (R's {@code type})
     * @return a row per feature
     */
    public List<FeatureUse> tidy(CountType type) {
        double[] shares = getVarPropsOverChain(type);
        int[][] counts = getVarCountsOverChain(type);
        return IntStream.range(0, shares.length)
                .mapToObj(j -> new FeatureUse(features.get(j), shares[j], Arrays.stream(counts).mapToLong(draw -> draw[j]).sum()))
                .sorted(Comparator.comparingDouble(FeatureUse::inclusionProportion).reversed()).toList(); // stable: ties in the features' order
    }

    private Results results(CountCall call) {
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> call.run(model, out));
                return Results.take(out.get(ADDRESS, 0));
            }
        });
    }

    /**
     * The depth of the deepest leaf of every tree.
     *
     * @return {@code depths[draw][tree]}
     */
    public int[][] treeDepths() {
        return counts(numDraws, numTrees, (model, out) -> (int) Native.TREE_SHAPES.invokeExact(model, out, MemorySegment.NULL));
    }

    /**
     * The number of nodes of every tree.
     *
     * @return {@code nodes[draw][tree]}
     */
    public int[][] treeNumNodes() {
        return counts(numDraws, numTrees, (model, out) -> (int) Native.TREE_SHAPES.invokeExact(model, MemorySegment.NULL, out));
    }

    /**
     * The number of iterations of each chain, the burn-in included, if the model has the record of its sampler: a model has it only in the program
     * that built it, not after {@link Bart#bartMachineLoad}.
     *
     * @return the number of iterations, or 0 without the record
     */
    public int numIterations() {
        return use(model -> Native.get(() -> (int) Native.NUM_ITERATIONS.invokeExact(model)));
    }

    /**
     * The number of chains.
     *
     * @return the number of chains
     */
    public int numChains() {
        return use(model -> Native.get(() -> (int) Native.NUM_CHAINS.invokeExact(model)));
    }

    /**
     * The number of iterations of each chain that were thrown away.
     *
     * @return the burn-in
     */
    public int numBurnIn() {
        return use(model -> Native.get(() -> (int) Native.NUM_BURN_IN.invokeExact(model)));
    }

    /**
     * sigma^2 after every iteration of every chain, the burn-in included. Regression only, and only with the record of the sampler.
     *
     * @return a row per iteration, from the start (row 0), and a column per chain
     */
    public Matrix sigsqRecord() {
        return record((model, out) -> (int) Native.SIGSQ_RECORD.invokeExact(model, out));
    }

    /**
     * The share of the trees whose proposal was accepted in every iteration of every chain. Only with the record of the sampler.
     *
     * @return a row per iteration, from the start (row 0, which is 0), and a column per chain
     */
    public Matrix acceptanceRecord() {
        return record((model, out) -> (int) Native.ACCEPTANCE_RECORD.invokeExact(model, out));
    }

    private Matrix record(CountCall call) {
        int rows = numIterations() + 1;
        int columns = numChains();
        return new Matrix(rows, columns, numbers(checkedSize(rows, columns), call));
    }

    private double[] numbers(int size, CountCall call) {
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(JAVA_DOUBLE, size);
                Native.call(() -> call.run(model, out));
                return out.toArray(JAVA_DOUBLE);
            }
        });
    }

    /** Frees the model's memory, after the calls that still use it. Closing it again does nothing. */
    @Override
    public void close() {
        cleanable.clean();
    }

    @Override
    public String toString() {
        return "BartModel[" + (classification ? "classification" : "regression") + ", " + numTrees + " trees, " + numDraws + " draws, " + features.size()
                + " features]";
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

    /** The engine's model, held for the time of a call of several models; leave() it after. */
    MemorySegment enter() {
        handle.enter();
        return handle.model;
    }

    void leave() {
        handle.leave();
        Reference.reachabilityFence(this);
    }

    @FunctionalInterface
    private interface TableCall {
        int run(MemorySegment model, MemorySegment table, Arena arena, MemorySegment out) throws Throwable;
    }

    @FunctionalInterface
    private interface CountCall {
        int run(MemorySegment model, MemorySegment out) throws Throwable;
    }

    private double[] results(DataTable data, int perRow, TableCall call) {
        return resultsOf(data, checkedSize(data.rows(), perRow), call);
    }

    private double[] resultsOf(DataTable data, int size, TableCall call) {
        return use(model -> {
            double[][] result = new double[1][];
            data.use((table, arena) -> {
                MemorySegment out = arena.allocate(JAVA_DOUBLE, Math.max(1, size));
                Native.call(() -> call.run(model, table, arena, out));
                result[0] = out.toArray(JAVA_DOUBLE);
            });
            return result[0];
        });
    }

    private Intervals intervals(DataTable data, TableCall call) {
        double[] ends = results(data, 2, call);
        int n = data.rows();
        return new Intervals(Arrays.copyOf(ends, n), Arrays.copyOfRange(ends, n, 2 * n));
    }

    private int[][] counts(int rows, int columns, CountCall call) {
        int size = checkedSize(rows, columns);
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(JAVA_INT, size);
                Native.call(() -> call.run(model, out));
                int[][] counts = new int[rows][columns];
                for (int i = 0; i < rows; i++) {
                    for (int j = 0; j < columns; j++) {
                        counts[i][j] = out.getAtIndex(JAVA_INT, i + (long) rows * j);
                    }
                }
                return counts;
            }
        });
    }

    private static int threads(int numThreads) {
        if (numThreads < 1) {
            throw new IllegalArgumentException("numThreads must be at least 1");
        }
        return numThreads;
    }

    static int checkedSize(long rows, long columns) {
        long size = rows * columns;
        if (size > Integer.MAX_VALUE - 8) {
            throw new IllegalArgumentException("the result has " + size + " elements, more than a Java array can hold: pass fewer rows at a time");
        }
        return (int) size;
    }
}
