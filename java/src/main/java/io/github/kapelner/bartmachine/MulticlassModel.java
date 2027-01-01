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
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;

/**
 * A model of three or more classes, as R's {@code bartMachine()} with a factor of more than two levels: K - 1 sequential binary probit models, the
 * multinomial probit with independent utilities (R's default), or with correlated utilities. The file holds the class labels, so a loaded model has
 * them. It can be used by several threads at once; {@link #close()} frees its memory, as for {@link BartModel}.
 */
public final class MulticlassModel implements SavedModel {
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
                    Native.MULTICLASS_FREE.invokeExact(model);
                    return null;
                });
            }
        }
    }

    private final Handle handle;
    private final Cleaner.Cleanable cleanable;
    private final ModelKind kind;
    private final MulticlassOptions.Method method;
    private final List<String> classLabels;
    private final int numDraws;
    private final int numTrees;
    private final List<String> classOrder;
    private final String referenceClass;
    private final List<String> features;
    private final List<TrainingColumn> columns;

    private MulticlassModel(MemorySegment model) {
        this.handle = new Handle(model);
        this.cleanable = CLEANER.register(this, handle);
        this.kind = ModelKind.of(Native.get(() -> (int) Native.MULTICLASS_KIND.invokeExact(model)));
        this.method = MulticlassOptions.Method.values()[Native.get(() -> (int) Native.MULTICLASS_METHOD.invokeExact(model))];
        int k = Native.get(() -> (int) Native.MULTICLASS_NUM_CLASSES.invokeExact(model));
        List<String> labels = new ArrayList<>();
        for (int c = 0; c < k; c++) {
            int at = c;
            labels.add(Native.get(() -> Native.string((MemorySegment) Native.MULTICLASS_CLASS_LABEL.invokeExact(model, at))));
        }
        this.classLabels = List.copyOf(labels);
        this.numDraws = Native.get(() -> (int) Native.MULTICLASS_NUM_SAMPLES.invokeExact(model));
        this.numTrees = Native.get(() -> (int) Native.MULTICLASS_NUM_TREES.invokeExact(model));
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment order = arena.allocate(JAVA_INT, Math.max(1, k));
            int n = Native.get(() -> (int) Native.MULTICLASS_CLASS_ORDER.invokeExact(model, order));
            List<String> found = new ArrayList<>();
            for (int i = 0; i < n; i++) {
                found.add(labels.get(order.getAtIndex(JAVA_INT, i)));
            }
            this.classOrder = List.copyOf(found);
        }
        int reference = Native.get(() -> (int) Native.MULTICLASS_REFERENCE_CLASS.invokeExact(model));
        this.referenceClass = reference < 0 ? null : labels.get(reference);
        List<String> names = new ArrayList<>();
        int numFeatures = Native.get(() -> (int) Native.MULTICLASS_NUM_FEATURES.invokeExact(model));
        for (int j = 0; j < numFeatures; j++) {
            int at = j;
            names.add(Native.get(() -> Native.string((MemorySegment) Native.MULTICLASS_FEATURE_NAME.invokeExact(model, at))));
        }
        this.features = List.copyOf(names);
        List<TrainingColumn> found = new ArrayList<>();
        int numColumns = Native.get(() -> (int) Native.MULTICLASS_NUM_COLUMNS.invokeExact(model));
        for (int j = 0; j < numColumns; j++) {
            int at = j;
            List<String> levels = new ArrayList<>();
            int numLevels = Native.get(() -> (int) Native.MULTICLASS_COLUMN_NUM_LEVELS.invokeExact(model, at));
            for (int l = 0; l < numLevels; l++) {
                int level = l;
                levels.add(Native.get(() -> Native.string((MemorySegment) Native.MULTICLASS_COLUMN_LEVEL.invokeExact(model, at, level))));
            }
            found.add(new TrainingColumn(Native.get(() -> Native.string((MemorySegment) Native.MULTICLASS_COLUMN_NAME.invokeExact(model, at))),
                    List.copyOf(levels)));
        }
        this.columns = List.copyOf(found);
    }

    /** {@link Bart#bartMachineMulticlass}. */
    static MulticlassModel fit(DataTable data, Response response, BartOptions options, MulticlassOptions multiclassOptions, RunOptions run) {
        return new MulticlassModel(fitOrStart(data, response, options, multiclassOptions, run, false));
    }

    /** {@link Bart#bartMachineMulticlassNoWait}. */
    static BartMachineBuild<MulticlassModel> start(DataTable data, Response response, BartOptions options, MulticlassOptions multiclassOptions, RunOptions run) {
        run.refuseProgress();
        return new BartMachineBuild<>(fitOrStart(data, response, options, multiclassOptions, run, true), run.verbose(), MulticlassModel::ofBuild);
    }

    private static MulticlassModel ofBuild(MemorySegment done) {
        return new MulticlassModel(BartModel.modelOf(done, Native.BUILD_MULTICLASS));
    }

    /** The engine's model or, with start, its build. */
    private static MemorySegment fitOrStart(DataTable data, Response response, BartOptions options, MulticlassOptions multiclassOptions, RunOptions run, boolean start) {
        MemorySegment[] made = new MemorySegment[1];
        build(data, response, options, multiclassOptions, run, (table, codes, labels, k, o, m, progress, stub, arena) -> {
            if (run.verbose()) {
                Native.message((buffer, size) -> (int) Native.MULTICLASS_FIT_MESSAGES.invokeExact(k, m, buffer, size));
            }
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> start ? (int) Native.FIT_MULTICLASS_START.invokeExact(table, codes, labels, k, o, m, run.numThreads(), out)
                    : (int) Native.FIT_MULTICLASS.invokeExact(table, codes, labels, k, o, m, run.numThreads(), stub, MemorySegment.NULL, out), progress);
            made[0] = out.get(ADDRESS, 0);
        });
        return made[0];
    }

    /** {@link Bart#bartMachineMulticlassCVNoWait}. */
    static BartMachineBuild<CvFit<MulticlassModel>> startCv(DataTable data, Response response, BartOptions options, MulticlassOptions multiclassOptions,
            CvOptions cvOptions, RunOptions run) {
        run.refuseProgress();
        MemorySegment[] made = new MemorySegment[1];
        build(data, response, options, multiclassOptions, run, (table, codes, labels, k, o, m, progress, stub, arena) -> {
            MemorySegment cv = cvOptions.forCall(data.rows(), arena);
            made[0] = BartMachineBuild.start(arena, out -> (int) Native.FIT_MULTICLASS_CV_START.invokeExact(table, codes, labels, k, o, m, cv, run.numThreads(), out));
        });
        BartMachineBuild.printCrossValidates(run);
        return new BartMachineBuild<>(made[0], run.verbose(), done -> {
            Results stats = BartMachineBuild.stats(done);
            return CvFit.of(ofBuild(done), stats);
        });
    }

    /** {@link Bart#bartMachineMulticlassCV}. */
    static CvFit<MulticlassModel> fitCv(DataTable data, Response response, BartOptions options, MulticlassOptions multiclassOptions,
            CvOptions cvOptions, RunOptions run) {
        List<CvFit<MulticlassModel>> result = new ArrayList<>();
        build(data, response, options, multiclassOptions, run, (table, codes, labels, k, o, m, progress, stub, arena) -> {
            MemorySegment cv = cvOptions.forCall(data.rows(), arena);
            if (run.verbose()) {
                Native.message((buffer, size) -> (int) Native.MULTICLASS_CV_MESSAGES.invokeExact(o, m, cv, MemorySegment.NULL, buffer, size));
            }
            MemorySegment out = arena.allocate(ADDRESS);
            MemorySegment stats = arena.allocate(ADDRESS);
            Native.call(() -> (int) Native.FIT_MULTICLASS_CV.invokeExact(table, codes, labels, k, o, m, cv, run.numThreads(), stub, MemorySegment.NULL,
                    out, stats), progress);
            MemorySegment found = stats.get(ADDRESS, 0);
            MulticlassModel model;
            Results copied;
            try {
                model = new MulticlassModel(out.get(ADDRESS, 0));
                if (run.verbose()) {
                    Native.message((buffer, size) -> (int) Native.MULTICLASS_CV_MESSAGES.invokeExact(o, m, cv, found, buffer, size));
                    Native.message((buffer, size) -> (int) Native.MULTICLASS_FIT_MESSAGES.invokeExact(k, m, buffer, size));
                }
            } finally {
                copied = Results.take(found);
            }
            result.add(CvFit.of(model, copied));
        });
        return result.get(0);
    }

    /** A call of a function that builds multiclass models. */
    @FunctionalInterface
    private interface Build {
        void run(MemorySegment table, MemorySegment codes, MemorySegment labels, int numClasses, MemorySegment options, MemorySegment multiclassOptions,
                Native.ProgressCall progress, MemorySegment progressStub, Arena arena);
    }

    private static void build(DataTable data, Response response, BartOptions options, MulticlassOptions multiclassOptions, RunOptions run, Build build) {
        run.refuseTreeIllustrations("models of three or more classes");
        if (!response.isMulticlass()) {
            throw new IllegalArgumentException("a multiclass model needs three or more classes; use BartModel for two");
        }
        if (response.size() != data.rows()) {
            throw new IllegalArgumentException("the response has " + response.size() + " values, the data " + data.rows() + " rows");
        }
        List<String> classes = response.classes();
        int[] y = Arrays.stream(response.values()).mapToInt(v -> (int) v).toArray();
        data.use((table, arena) -> {
            MemorySegment labels = arena.allocate(ADDRESS, classes.size());
            for (int c = 0; c < classes.size(); c++) {
                labels.setAtIndex(ADDRESS, c, arena.allocateFrom(classes.get(c)));
            }
            Native.ProgressCall progress = Native.ProgressCall.of(run);
            build.run(table, arena.allocateFrom(JAVA_INT, y), labels, classes.size(), options.forCall(data, false, arena),
                    multiclassOptions.forCall(classes, arena), progress, Native.ProgressCall.stub(progress, arena), arena);
        });
    }

    /**
     * Reads a model from the bytes that {@link #toBytes()} gives.
     *
     * @param bytes the content of a model file
     * @return the model
     */
    public static MulticlassModel fromBytes(byte[] bytes) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment buffer = arena.allocate(Math.max(1, bytes.length));
            MemorySegment.copy(bytes, 0, buffer, JAVA_BYTE, 0, bytes.length);
            MemorySegment out = arena.allocate(ADDRESS);
            long size = bytes.length;
            Native.call(() -> (int) Native.MULTICLASS_DESERIALIZE.invokeExact(buffer, size, out));
            return new MulticlassModel(out.get(ADDRESS, 0));
        }
    }

    /**
     * Saves the model (version 3 of the model file, with the class labels), which the packages of every language and R read.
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
                Native.call(() -> (int) Native.MULTICLASS_SERIALIZE.invokeExact(model, MemorySegment.NULL, size));
                MemorySegment buffer = arena.allocate(BartModel.checkedSize(size.get(JAVA_LONG, 0), 1));
                Native.call(() -> (int) Native.MULTICLASS_SERIALIZE.invokeExact(model, buffer, size));
                return buffer.toArray(JAVA_BYTE);
            }
        });
    }

    /**
     * Which kind of model it is.
     *
     * @return one of the kinds {@code MULTICLASS_...}
     */
    @Override
    public ModelKind kind() {
        return kind;
    }

    /**
     * The method.
     *
     * @return the method
     */
    public MulticlassOptions.Method method() {
        return method;
    }

    /**
     * The classes, in the order of the columns of the probabilities (sorted).
     *
     * @return the classes
     */
    public List<String> classLabels() {
        return classLabels;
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
     * The number of trees of every forest.
     *
     * @return the number of trees
     */
    public int numTrees() {
        return numTrees;
    }

    /**
     * The class of every forest and then the last class: sequential, the order of the binary models; probit, the classes of the utilities and
     * then the reference class.
     *
     * @return the classes
     */
    public List<String> classOrder() {
        return classOrder;
    }

    /**
     * Probit: the class whose utility is 0.
     *
     * @return the class, or null for the other methods
     */
    public String referenceClass() {
        return referenceClass;
    }

    /**
     * The features that the trees split on.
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
     * The posterior mean probability of every class at every row.
     *
     * @param data new data
     * @param numThreads the most threads the engine uses
     * @return a row per row of the data and a column per class ({@link #classLabels()})
     */
    public Matrix predict(DataTable data, int numThreads) {
        int size = BartModel.checkedSize(data.rows(), classLabels.size());
        double[] out = results(data, size, (model, table, to) ->
                (int) Native.MULTICLASS_PROBABILITIES.invokeExact(model, table, threads(numThreads), to, MemorySegment.NULL));
        return new Matrix(data.rows(), classLabels.size(), out);
    }

    /**
     * The posterior mean probability of every class at every row.
     *
     * @param data new data
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return a row per row of the data and a column per class ({@link #classLabels()})
     */
    public Matrix predict(DataTable data, RunOptions run) {
        warnOfNewData(data, run);
        return predict(data, run.numThreads());
    }

    private void warnOfNewData(DataTable data, RunOptions run) {
        if (run.verbose()) {
            use(model -> {
                data.use((table, arena) ->
                        Native.warning((buffer, size) -> (int) Native.MULTICLASS_NEW_DATA_WARNING.invokeExact(model, table, buffer, size)));
                return null;
            });
        }
    }

    /**
     * Every posterior draw of the probability of every class.
     *
     * @param data new data
     * @param numThreads the most threads the engine uses
     * @return by class, a matrix with a row per row of the data and a column per draw
     */
    public Map<String, Matrix> bartMachineGetPosterior(DataTable data, int numThreads) {
        int block = BartModel.checkedSize(data.rows(), numDraws);
        double[] out = results(data, BartModel.checkedSize(block, classLabels.size()), (model, table, to) ->
                (int) Native.MULTICLASS_PROBABILITIES.invokeExact(model, table, threads(numThreads), MemorySegment.NULL, to));
        Map<String, Matrix> draws = new LinkedHashMap<>();
        for (int k = 0; k < classLabels.size(); k++) {
            draws.put(classLabels.get(k), new Matrix(data.rows(), numDraws, Arrays.copyOfRange(out, block * k, block * (k + 1))));
        }
        return draws;
    }

    /**
     * Every posterior draw of the probability of every class.
     *
     * @param data new data
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return by class, a matrix with a row per row of the data and a column per draw
     */
    public Map<String, Matrix> bartMachineGetPosterior(DataTable data, RunOptions run) {
        warnOfNewData(data, run);
        return bartMachineGetPosterior(data, run.numThreads());
    }

    /**
     * R's {@code pd_plot()}: the partial dependence of the probability of every class on a feature, with its 95% credible band in the figure.
     *
     * @param data the data to average over, such as the training data
     * @param j one of {@link #featureNames()}
     * @param values the values of the feature
     * @return the averages and the figure
     */
    public MulticlassPartialDependence pdPlot(DataTable data, String j, double[] values) {
        return pdPlot(data, j, values, 0.95, true, RunOptions.defaults().numThreads());
    }

    /**
     * R's {@code pd_plot()}: the partial dependence of the probability of every class on a feature, the average prediction over the rows of the data when the feature has each
     * of the values in all rows. The figure has a panel per class.
     *
     * @param data the data to average over, such as the training data
     * @param j one of {@link #featureNames()}
     * @param values the values of the feature
     * @param confLevel the probability of the credible bands in the figure, such as 0.95
     * @param plot whether the result has the figure
     * @param numThreads the most threads the engine uses
     * @return the averages and, with {@code plot}, the figure (else null)
     */
    public MulticlassPartialDependence pdPlot(DataTable data, String j, double[] values, double confLevel, boolean plot, int numThreads) {
        Map<String, Matrix> averages = averages(data, j, values, numThreads);
        return new MulticlassPartialDependence(values.clone(), averages, plot ? Plots.pdPlotMulticlass(values, averages, confLevel, j) : null);
    }

    /** By class, a row per value and a column per posterior draw. */
    private Map<String, Matrix> averages(DataTable data, String j, double[] values, int numThreads) {
        int at = features.indexOf(j);
        if (at < 0) {
            throw new IllegalArgumentException("the model has no feature \"" + j + "\"; it has " + features);
        }
        int block = BartModel.checkedSize(values.length, numDraws);
        double[] out;
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment v = arena.allocateFrom(JAVA_DOUBLE, values.length == 0 ? new double[1] : values);
            out = results(data, BartModel.checkedSize(block, classLabels.size()), (model, table, to) ->
                    (int) Native.MULTICLASS_PARTIAL_DEPENDENCE.invokeExact(model, table, at, v, values.length, threads(numThreads), to));
        }
        Map<String, Matrix> averages = new LinkedHashMap<>();
        for (int k = 0; k < classLabels.size(); k++) {
            averages.put(classLabels.get(k), new Matrix(values.length, numDraws, Arrays.copyOfRange(out, block * k, block * (k + 1))));
        }
        return averages;
    }

    /**
     * How much every forest of the model uses each feature, by the splits.
     *
     * @return the shares by forest and their average
     */
    public MulticlassImportance investigateVarImportance() {
        return investigateVarImportance(CountType.SPLITS);
    }

    /**
     * How much every forest of the model uses each feature (R's {@code investigate_var_importance()} of a multiclass model, which fits no other models).
     * A loaded model has it too.
     *
     * @param type whether to count the splits on a feature or the trees that split on it (R's {@code type})
     * @return the shares by forest and their average
     */
    public MulticlassImportance investigateVarImportance(CountType type) {
        Results r = use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.MULTICLASS_INCLUSION.invokeExact(model, type.ordinal(), out));
                return Results.take(out.get(ADDRESS, 0));
            }
        });
        String suffix = method == MulticlassOptions.Method.SEQUENTIAL ? " vs later" : "";
        List<String> forests = Arrays.stream(r.integers("forest_class")).mapToObj(k -> classLabels.get(k) + suffix).toList();
        return new MulticlassImportance(features, forests, r.matrix("by_forest"), r.get("mean"));
    }

    /**
     * R's {@code cov_importance_test()} for three or more classes: compares the in-sample multiclass Brier score of the model of the data with those of models of
     * permuted data. R has no early stop here.
     *
     * @param data the predictors
     * @param response {@link Response#classes(String[])} of three or more classes
     * @param options the settings of the fits
     * @param multiclassOptions the method and its settings
     * @param covariates the columns whose rows are permuted together; empty to permute the response instead
     * @param numPermutations the number of models of permuted data (100 in R)
     * @param run the number of threads and the progress function
     * @return the scores and the p-value; the smaller a score, the better the fit
     */
    public static PermutationTest covImportanceTest(DataTable data, Response response, BartOptions options, MulticlassOptions multiclassOptions,
            List<String> covariates, int numPermutations, RunOptions run) {
        PermutationTest[] result = new PermutationTest[1];
        build(data, response, options, multiclassOptions, run, (table, codes, labels, k, o, m, progress, stub, arena) -> {
            int numColumns = covariates.size();
            MemorySegment at = arena.allocate(JAVA_INT, Math.max(1, numColumns));
            for (int i = 0; i < numColumns; i++) {
                at.setAtIndex(JAVA_INT, i, data.indexOf(covariates.get(i)));
            }
            MemorySegment fit = arena.allocate(JAVA_DOUBLE);
            MemorySegment permuted = arena.allocate(JAVA_DOUBLE, Math.max(1, numPermutations));
            MemorySegment p = arena.allocate(JAVA_DOUBLE);
            Native.call(() -> (int) Native.MULTICLASS_PERMUTATION_TEST.invokeExact(table, codes, labels, k, o, m, at, numColumns, numPermutations,
                    run.numThreads(), stub, MemorySegment.NULL, fit, permuted, p), progress);
            result[0] = new PermutationTest(fit.get(JAVA_DOUBLE, 0), permuted.toArray(JAVA_DOUBLE), p.get(JAVA_DOUBLE, 0));
        });
        return result[0];
    }

    /**
     * Central intervals of the probability of every class.
     *
     * @param data new data
     * @param confLevel the probability of each interval, such as 0.95
     * @param numThreads the most threads the engine uses
     * @return by class, an interval per row
     */
    public Map<String, Intervals> calcCredibleIntervals(DataTable data, double confLevel, int numThreads) {
        int n = data.rows();
        double[] out = results(data, BartModel.checkedSize(2L * n, classLabels.size()), (model, table, to) ->
                (int) Native.MULTICLASS_CREDIBLE_INTERVALS.invokeExact(model, table, confLevel, threads(numThreads), to));
        Map<String, Intervals> intervals = new LinkedHashMap<>();
        for (int k = 0; k < classLabels.size(); k++) {
            intervals.put(classLabels.get(k), new Intervals(Arrays.copyOfRange(out, 2 * n * k, 2 * n * k + n),
                    Arrays.copyOfRange(out, 2 * n * k + n, 2 * n * (k + 1))));
        }
        return intervals;
    }

    /**
     * Central intervals of the probability of every class.
     *
     * @param data new data
     * @param confLevel the probability of each interval, such as 0.95
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return by class, an interval per row
     */
    public Map<String, Intervals> calcCredibleIntervals(DataTable data, double confLevel, RunOptions run) {
        warnOfNewData(data, run);
        return calcCredibleIntervals(data, confLevel, run.numThreads());
    }

    /**
     * The most probable class of every row.
     *
     * @param data new data
     * @param numThreads the most threads the engine uses
     * @return a class per row
     */
    public String[] predictClass(DataTable data, int numThreads) {
        return mostProbable(predict(data, numThreads));
    }

    private String[] mostProbable(Matrix p) {
        String[] out = new String[p.rows()];
        for (int i = 0; i < out.length; i++) {
            int best = 0;
            for (int k = 1; k < p.columns(); k++) {
                if (p.get(i, k) > p.get(i, best)) {
                    best = k;
                }
            }
            out[i] = classLabels.get(best);
        }
        return out;
    }

    /**
     * R's {@code bart_predict_for_test_data()} of a multiclass model: the predictions of new data and their errors.
     *
     * @param newData new data
     * @param newY their classes
     * @return the most probable classes, the probabilities and the errors
     */
    public MulticlassTestPredictions bartPredictForTestData(DataTable newData, String[] newY) {
        return bartPredictForTestData(newData, newY, RunOptions.defaults());
    }

    /**
     * R's {@code bart_predict_for_test_data()} of a multiclass model: the predictions of new data and their errors.
     *
     * @param newData new data
     * @param newY their classes
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return the most probable classes, the probabilities and the errors
     */
    public MulticlassTestPredictions bartPredictForTestData(DataTable newData, String[] newY, RunOptions run) {
        BartModel.checkClasses(newY, classLabels);
        Matrix pHat = predict(newData, run);
        return new MulticlassTestPredictions(mostProbable(pHat), pHat, errors(newY, pHat, classLabels));
    }

    /**
     * The most probable class of every row.
     *
     * @param data new data
     * @param run the number of threads and whether R's warning about new columns and levels is printed ({@link RunOptions#withVerbose})
     * @return a class per row
     */
    public String[] predictClass(DataTable data, RunOptions run) {
        warnOfNewData(data, run);
        return predictClass(data, run.numThreads());
    }

    /**
     * R's {@code bart_machine_convergence_diagnostics()} of a multiclass model and its {@code print()}: the number of leaves of every forest and the
     * probability of every class at the rows. The results are those of a {@link BartModel} and {@code class}, the place of the class of each quantity in
     * {@link #classLabels()}, from 0 (for the leaves, that of the forest). Only for a model that this program built: a file has no record of the
     * chains.
     *
     * @param training the data the model was fitted to, or null when the probabilities are not checked ({@code numRows} 0)
     * @param options the rows, thresholds and Geweke fractions
     * @param numThreads the most threads the engine uses
     * @return the diagnostics and R's text
     */
    public ConvergenceDiagnostics bartMachineConvergenceDiagnostics(DataTable training, ConvergenceOptions options, int numThreads) {
        int threads = threads(numThreads);
        return use(model -> ConvergenceDiagnostics.of(training, options, (table, numRows, rows, out) ->
                (int) Native.MULTICLASS_CONVERGENCE_DIAGNOSTICS.invokeExact(model, table, numRows, rows, options.rhatThreshold(), options.gewekeFrac1(),
                        options.gewekeFrac2(), options.gewekeZThreshold(), threads, out), (results, buffer, size) ->
                (int) Native.MULTICLASS_CONVERGENCE_TEXT.invokeExact(model, results, options.maxRowsShown(), buffer, size)));
    }

    /**
     * {@link #bartMachineConvergenceDiagnostics(DataTable, ConvergenceOptions, int)} with R's defaults.
     *
     * @param training the data the model was fitted to (a model does not keep them)
     * @return the diagnostics and R's text
     */
    public ConvergenceDiagnostics bartMachineConvergenceDiagnostics(DataTable training) {
        return bartMachineConvergenceDiagnostics(training, ConvergenceOptions.defaults(), RunOptions.defaults().numThreads());
    }

    /**
     * The text R's {@code summary()} and {@code print()} show for the model, line for line: the method, the order of the classes or the reference class
     * and the mean covariance of the utilities, the size of the training data, how long the build took and the in-sample confusion matrix. A model that
     * was loaded does not keep its training data, so its text says so, as in R. {@link #toString()} stays one line.
     *
     * @return the text, ending in a newline
     */
    public String summary() {
        return use(model -> Native.text((buffer, size) -> (int) Native.MULTICLASS_SUMMARY.invokeExact(model, buffer, size)));
    }

    /**
     * The text of {@link #summary()} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param test rows that the model was not fitted to, and their responses
     * @return the text, ending in a newline
     */
    public String summary(HeldOutData test) {
        return use(model -> test.in(summary(), classLabels, true, (table, y, out) ->
                (int) Native.MULTICLASS_HELD_OUT_ERRORS.invokeExact(model, table, y, threads(RunOptions.defaults().numThreads()), out)));
    }

    /**
     * The list that R's {@code summary()} returns: {@code n}, {@code num_trees}, {@code num_burn_in}, {@code num_samples}, {@code time_to_build} and,
     * unless the model was loaded, {@code confusion_matrix} ((K + 1) x (K + 1)).
     *
     * @return the numbers behind {@link #summary()}
     */
    public SummaryValues summaryValues() {
        Results values = use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.MULTICLASS_SUMMARY_VALUES.invokeExact(model, out));
                return Results.take(out.get(ADDRESS, 0));
            }
        });
        return new SummaryValues(Bart.engineVersion(), "multiclass", null, classLabels, method.name().toLowerCase(java.util.Locale.ROOT), values);
    }

    /**
     * The list of {@link #summaryValues()} with the held-out errors, as R's {@code summary(new_data = , new_y = )}.
     *
     * @param test rows that the model was not fitted to, and their responses
     * @return the numbers behind {@link #summary(HeldOutData)}
     */
    public SummaryValues summaryValues(HeldOutData test) {
        return summaryValues().with(use(model -> test.values(classLabels, true, (table, y, out) ->
                (int) Native.MULTICLASS_HELD_OUT_ERRORS.invokeExact(model, table, y, threads(RunOptions.defaults().numThreads()), out))));
    }

    /**
     * What fitting gives (none after loading): {@code p_hat_train} (n x K), {@code counts} (K x K, actual by predicted), {@code misclassified},
     * {@code brier}, {@code log_loss} of the in-sample probabilities, {@code num_leaves_1}, ... per forest and, for the probit, {@code sigma22}.
     *
     * @return the results
     */
    public Results fitResults() {
        return use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(ADDRESS);
                Native.call(() -> (int) Native.MULTICLASS_FIT_RESULTS.invokeExact(model, out));
                return Results.take(out.get(ADDRESS, 0));
            }
        });
    }

    /**
     * Probit: the covariance of the utilities of every kept draw, in the order of {@link #classOrder()}.
     *
     * @return a (K - 1) x (K - 1) matrix per draw
     * @throws IllegalStateException for the other methods, which have none
     */
    public List<Matrix> covariances() {
        if (method != MulticlassOptions.Method.PROBIT) {
            throw new IllegalStateException("a model of the method " + method + " has no covariances; only the probit has"); // the engine gives none
        }
        int d = classLabels.size() - 1;
        int block = d * d;
        double[] all = use(model -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment out = arena.allocate(JAVA_DOUBLE, Math.max(1, (long) block * numDraws));
                Native.call(() -> (int) Native.MULTICLASS_COVARIANCES.invokeExact(model, out));
                return out.asSlice(0, (long) block * numDraws * Double.BYTES).toArray(JAVA_DOUBLE);
            }
        });
        List<Matrix> out = new ArrayList<>();
        for (int s = 0; s < numDraws; s++) {
            out.add(new Matrix(d, d, Arrays.copyOfRange(all, block * s, block * (s + 1))));
        }
        return List.copyOf(out);
    }

    /**
     * The errors of probabilities for the classes: {@code counts} (K x K, actual by predicted), {@code misclassified}, {@code brier},
     * {@code log_loss}.
     *
     * @param y the class of every row
     * @param probabilities a row per row and a column per class, as {@link #predict} gives
     * @param classLabels the classes of the columns
     * @return the results
     */
    public static Results errors(String[] y, Matrix probabilities, List<String> classLabels) {
        if (y.length != probabilities.rows() || classLabels.size() != probabilities.columns()) {
            throw new IllegalArgumentException("the probabilities must have a row per class given and a column per class label");
        }
        int[] codes = new int[y.length];
        for (int i = 0; i < y.length; i++) {
            codes[i] = classLabels.indexOf(y[i]);
            if (codes[i] < 0) {
                throw new IllegalArgumentException("\"" + y[i] + "\" is not one of the classes");
            }
        }
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment c = arena.allocateFrom(JAVA_INT, codes.length == 0 ? new int[1] : codes);
            double[] values = probabilities.toArray();
            MemorySegment p = arena.allocateFrom(JAVA_DOUBLE, values.length == 0 ? new double[1] : values);
            MemorySegment out = arena.allocate(ADDRESS);
            int n = y.length;
            int k = classLabels.size();
            Native.call(() -> (int) Native.MULTICLASS_ERRORS.invokeExact(c, p, n, k, out));
            return Results.take(out.get(ADDRESS, 0));
        }
    }

    /** Frees the model's memory, after the calls that still use it. Closing it again does nothing. */
    @Override
    public void close() {
        cleanable.clean();
    }

    @Override
    public String toString() {
        return "MulticlassModel[" + kind.label() + ", classes " + classLabels + ", " + numTrees + " trees, " + numDraws + " draws]";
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
    private interface TableCall {
        int run(MemorySegment model, MemorySegment table, MemorySegment out) throws Throwable;
    }

    private double[] results(DataTable data, int size, TableCall call) {
        return use(model -> {
            double[][] result = new double[1][];
            data.use((table, arena) -> {
                MemorySegment out = arena.allocate(JAVA_DOUBLE, Math.max(1, size));
                Native.call(() -> call.run(model, table, out));
                result[0] = out.asSlice(0, (long) size * Double.BYTES).toArray(JAVA_DOUBLE);
            });
            return result[0];
        });
    }

    private static int threads(int numThreads) {
        if (numThreads < 1) {
            throw new IllegalArgumentException("numThreads must be at least 1");
        }
        return numThreads;
    }
}
