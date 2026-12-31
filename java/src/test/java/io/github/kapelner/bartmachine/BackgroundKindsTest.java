package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.function.DoubleFunction;
import java.util.function.Predicate;
import java.util.function.Supplier;
import java.util.function.UnaryOperator;
import java.util.stream.IntStream;
import org.junit.jupiter.api.Test;

/** The methods with NoWait of the models that have several forests or fits and of cross-validations, and the convergence of a build ({@link BackgroundTest} has the others). */
class BackgroundKindsTest {
    /** Far more samples than any test waits for. */
    private static final int LONG = 400_000;
    private static final int N = 120;
    private static final RunOptions TWO = RunOptions.threads(2);
    private static final Random RANDOM = new Random(1);
    private static final double[] A = RANDOM.doubles(N).toArray();
    private static final double[] B = RANDOM.doubles(N).toArray();
    private static final double[] C = RANDOM.doubles(N).toArray();
    private static final double[] NOISE = row(i -> RANDOM.nextGaussian());
    private static final DataTable X = DataTable.builder().numbers("a", A).numbers("b", B).numbers("c", C).build();
    private static final double[] Y = row(i -> 5 * A[i] + 0.3 * NOISE[i]);
    private static final double[] VARYING = row(i -> 5 * A[i] + NOISE[i] * (B[i] > 0.5 ? 3 : 0.1));
    private static final double[] MIXED = row(i -> Y[i] + RANDOM.nextGaussian());
    private static final List<String> LEVELS = List.of("a", "b", "c");
    private static final String[] CLASSES = labels(MIXED, v -> v < 1.5 ? "a" : v < 3.5 ? "b" : "c");
    private static final double[] TREATMENT = row(i -> RANDOM.nextDouble() < 0.3 + 0.4 * B[i] ? 1 : 0);
    private static final double[] TIMES = row(i -> 1 + RANDOM.nextInt(4));
    private static final int[] EVENT = IntStream.range(0, N).map(i -> RANDOM.nextDouble() < 0.7 ? 1 : 0).toArray();
    private static final int[] EVENT_TYPES = IntStream.range(0, N).map(i -> RANDOM.nextInt(3)).toArray();
    private static final double[][] HISTORIES = Arrays.stream(TIMES).mapToObj(t -> t > 2 ? new double[] {1, 2} : new double[0]).toArray(double[][]::new);
    private static final double[] WITH_ZEROS = row(i -> CLASSES[i].equals("a") ? 0 : Math.abs(Y[i]) + 0.1);
    private static final double[] COUNTS = row(i -> Math.floor(-2 * Math.exp(A[i]) * Math.log(1 - RANDOM.nextDouble())));
    private static final WrapperOptions PLAIN = WrapperOptions.builder().build();
    private static final ExtendedOptions NONE = ExtendedOptions.builder().build();

    private interface PerRow {
        double of(int i);
    }

    private static double[] row(PerRow value) {
        return IntStream.range(0, N).mapToDouble(value::of).toArray();
    }

    private static String[] labels(double[] of, DoubleFunction<String> label) {
        return Arrays.stream(of).mapToObj(label).toArray(String[]::new);
    }

    @FunctionalInterface
    private interface Fit<M> {
        M run(BartOptions options, RunOptions run);
    }

    /** A kind of model: the method that waits and the one that does not. */
    private record Kind(BartOptions defaults, Fit<SavedModel> fit, Fit<BartMachineBuild<? extends SavedModel>> start) {
        BartOptions options(int numBurnIn, int numSamples, int numChains) {
            return defaults.toBuilder().numTrees(8).numBurnIn(numBurnIn).numSamples(numSamples).numChains(numChains).seed(3).build();
        }

        SavedModel fit(int numSamples, int numChains) {
            return fit.run(options(20, numSamples, numChains), TWO);
        }

        BartMachineBuild<? extends SavedModel> start(int numBurnIn, int numSamples, int numChains) {
            return start.run(options(numBurnIn, numSamples, numChains), TWO);
        }
    }

    private static Kind multiclass(MulticlassOptions.Method method) {
        MulticlassOptions m = MulticlassOptions.builder().multiclassMethod(method).build();
        return new Kind(BartOptions.defaults(), (o, run) -> Bart.bartMachineMulticlass(X, Response.classes(CLASSES), o, m, run),
                (o, run) -> Bart.bartMachineMulticlassNoWait(X, Response.classes(CLASSES), o, m, run));
    }

    private static Kind causal(WrapperOptions w) {
        return new Kind(BartOptions.defaults(), (o, run) -> Bart.bartMachineCausal(X, TREATMENT, Y, o, w, run), (o, run) -> Bart.bartMachineCausalNoWait(X, TREATMENT, Y, o, w, run));
    }

    private static Kind bcf(UnaryOperator<BcfOptions.Builder> change) {
        BcfOptions b = change.apply(BcfOptions.builder().numEffectTrees(5)).build();
        return new Kind(BcfModel.defaultOptions(), (o, run) -> Bart.bartMachineBcf(X, TREATMENT, Y, o, b, run), (o, run) -> Bart.bartMachineBcfNoWait(X, TREATMENT, Y, o, b, run));
    }

    private static final Map<String, Kind> KINDS = new LinkedHashMap<>();
    private static final Map<String, Kind> CAUSAL = new LinkedHashMap<>();
    private static final Map<String, Kind> ALL = new LinkedHashMap<>();

    static {
        for (MulticlassOptions.Method method : MulticlassOptions.Method.values()) {
            KINDS.put(method.name(), multiclass(method));
        }
        BartOptions defaults = BartOptions.defaults();
        WrapperOptions negativeBinomial = WrapperOptions.builder().family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).build();
        KINDS.put("survival", new Kind(defaults, (o, run) -> Bart.bartMachineSurvival(X, TIMES, EVENT, o, PLAIN, run),
                (o, run) -> Bart.bartMachineSurvivalNoWait(X, TIMES, EVENT, o, PLAIN, run)));
        KINDS.put("competing risks", new Kind(defaults, (o, run) -> Bart.bartMachineCompetingRisks(X, TIMES, EVENT_TYPES, o, PLAIN, run),
                (o, run) -> Bart.bartMachineCompetingRisksNoWait(X, TIMES, EVENT_TYPES, o, PLAIN, run)));
        KINDS.put("recurrent", new Kind(defaults, (o, run) -> Bart.bartMachineRecurrent(X, HISTORIES, TIMES, o, PLAIN, run),
                (o, run) -> Bart.bartMachineRecurrentNoWait(X, HISTORIES, TIMES, o, PLAIN, run)));
        KINDS.put("hurdle", new Kind(defaults, (o, run) -> Bart.bartMachineHurdle(X, WITH_ZEROS, o, PLAIN, run), (o, run) -> Bart.bartMachineHurdleNoWait(X, WITH_ZEROS, o, PLAIN, run)));
        KINDS.put("count", new Kind(defaults, (o, run) -> Bart.bartMachineCount(X, COUNTS, o, negativeBinomial, run),
                (o, run) -> Bart.bartMachineCountNoWait(X, COUNTS, o, negativeBinomial, run)));
        KINDS.put("causal without scores", causal(WrapperOptions.builder().propensity(WrapperOptions.Propensity.NONE).build()));
        CAUSAL.put("causal", causal(PLAIN));
        CAUSAL.put("bcf", bcf(b -> b));
        ALL.putAll(KINDS);
        ALL.putAll(CAUSAL);
    }

    private static void until(BartMachineBuild<?> build, Predicate<BuildProgress> reached) throws InterruptedException {
        long end = System.nanoTime() + 60_000_000_000L;
        while (!reached.test(build.bartMachineProgress(false)) && System.nanoTime() < end) {
            Thread.sleep(10);
        }
    }

    private static <M extends AutoCloseable> M stopAfterSamples(BartMachineBuild<M> build) throws InterruptedException {
        until(build, now -> now.numSamplesCompleted() >= 5);
        return build.bartMachineStop().bartMachineWait();
    }

    private static Results fitResults(SavedModel model) {
        return switch (model) {
            case WrapperModel m -> m.fitResults();
            case MulticlassModel m -> m.fitResults();
            case BcfModel m -> m.fitResults();
            default -> throw new AssertionError(model.kind());
        };
    }

    private static void sameResults(Results expected, Results actual) {
        assertEquals(expected.names(), actual.names());
        for (String name : expected.names()) {
            assertArrayEquals(expected.get(name), actual.get(name), name);
        }
    }

    private static int numDraws(SavedModel model) {
        return switch (model) {
            case WrapperModel m -> m.numDraws();
            case MulticlassModel m -> m.numDraws();
            case BcfModel m -> m.numDraws();
            case BartModel m -> m.numDraws();
            case ExtendedModel m -> m.numDraws();
        };
    }

    private static String printed(Runnable run) {
        PrintStream before = System.out;
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        System.setOut(new PrintStream(bytes, true, StandardCharsets.UTF_8));
        try {
            run.run();
        } finally {
            System.setOut(before);
        }
        return bytes.toString(StandardCharsets.UTF_8);
    }

    @Test
    void theModelIsThatOfAFitThatWaits() {
        ALL.forEach((name, kind) -> {
            for (int chains = 1; chains <= 2; chains++) {
                try (BartMachineBuild<? extends SavedModel> build = kind.start(20, 31, chains); SavedModel model = build.bartMachineWait(); SavedModel waited = kind.fit(31, chains)) {
                    assertSame(model, build.bartMachineWait());
                    assertArrayEquals(waited.toBytes(), model.toBytes(), name);
                    sameResults(fitResults(waited), fitResults(model));
                    BuildProgress now = build.bartMachineProgress();
                    assertTrue(now.done() && !now.stopped() && !now.failed(), name);
                    assertEquals(1, now.progress(), name);
                    assertEquals(31, now.numSamplesCompleted(), name);
                    assertTrue(now.convergence().isEmpty() && now.samplingError().isEmpty() && now.crossValidated().isEmpty(), name);
                }
            }
        });
    }

    @Test
    void aStoppedModelIsThatOfAShorterRun() throws InterruptedException {
        for (Map.Entry<String, Kind> kind : KINDS.entrySet()) {
            for (int chains = 1; chains <= 2; chains++) {
                try (BartMachineBuild<? extends SavedModel> build = kind.getValue().start(20, LONG, chains); SavedModel model = stopAfterSamples(build)) {
                    int samples = numDraws(model);
                    assertTrue(samples >= 2 && samples < LONG, kind.getKey());
                    // a chain that had not begun is left out where the forests are updated in turn; the file has no number of chains to ask for, so both are tried
                    boolean same = false;
                    for (int c = 1; c <= chains && !same; c++) {
                        try (SavedModel shorter = kind.getValue().fit(samples, c)) {
                            same = Arrays.equals(shorter.toBytes(), model.toBytes());
                            if (same) {
                                sameResults(fitResults(shorter), fitResults(model));
                            }
                        }
                    }
                    assertTrue(same, kind.getKey());
                    assertTrue(build.bartMachineProgress().stopped());
                }
            }
        }
    }

    @Test
    void aStoppedCausalModelHasAllOfItsPropensityScores() throws InterruptedException {
        // its propensity model is as long as its outcome model, that of a Bayesian causal forest is short
        try (BartMachineBuild<? extends SavedModel> build = CAUSAL.get("causal").start(20, 20_000, 1); WrapperModel model = (WrapperModel) stopAfterSamples(build)) {
            double[] scores = model.fitResults().get("propensity");
            assertTrue(model.numDraws() >= 5);
            try (WrapperModel shorter = (WrapperModel) causal(WrapperOptions.builder().propensityScores(scores).build()).fit(model.numDraws(), 1)) {
                sameResults(shorter.fitResults(), model.fitResults());
                assertArrayEquals(shorter.predictCausal(X, scores, 0.95, 2).get("cate_mean"), model.predictCausal(X, null, 0.95, 2).get("cate_mean"));
            }
        }
        try (BartMachineBuild<? extends SavedModel> build = CAUSAL.get("bcf").start(20, LONG, 1); BcfModel model = (BcfModel) stopAfterSamples(build)) {
            double[] scores = model.fitResults().get("propensity");
            assertTrue(model.numDraws() >= 5);
            try (BcfModel shorter = (BcfModel) bcf(b -> b.propensityScores(scores)).fit(model.numDraws(), 1)) {
                sameResults(shorter.fitResults(), model.fitResults());
            }
        }
    }

    private static void noModel(String expected, BartMachineBuild<?> build) {
        String message = assertThrows(BartException.class, () -> build.bartMachineStop().bartMachineWait()).getMessage();
        assertTrue(message.contains(expected), message);
        assertFalse(build.bartMachineProgress().failed());
        build.close();
    }

    @Test
    void stoppedBeforeThereIsAModelIsAnError() throws InterruptedException {
        for (Kind kind : KINDS.values()) {
            noModel("burn-in", kind.start(LONG, 10, 2));
        }
        noModel("propensity scores", CAUSAL.get("causal").start(LONG, LONG, 1));
        noModel("The build was stopped", CAUSAL.get("bcf").start(LONG, LONG, 1)); // the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
        BartMachineBuild<?> build = CAUSAL.get("bcf").start(LONG, 10, 1); // the scores are there, but the outcome model is in its burn-in
        until(build, now -> now.iterationsByModel().get(0, 1) > 0);
        noModel("burn-in", build);
    }

    @Test
    void theProgressOfSeveralForests() throws InterruptedException {
        Kind risks = KINDS.get("competing risks");
        try (BartMachineBuild<?> build = risks.start().run(risks.options(20, LONG, 2), TWO.withVerbose(true))) {
            until(build, now -> now.numSamplesCompleted() > 0);
            BuildProgress[] now = new BuildProgress[1];
            String text = printed(() -> now[0] = build.bartMachineProgress());
            assertTrue(text.contains("% of the work"), text);
            assertEquals(List.of("event_1", "event_2"), now[0].models());
            assertEquals(4, now[0].iterations().length);
            assertEquals(2, now[0].iterationsByModel().rows());
            assertEquals(2, now[0].iterationsByModel().columns());
            assertEquals(2, now[0].numIterationsByModel().length);
            assertEquals(now[0].numIterationsByModel()[0] + now[0].numIterationsByModel()[1], now[0].numIterations());
            assertTrue(now[0].numIterations() >= LONG / 2 && now[0].progress() > 0 && now[0].progress() < 1 && now[0].timeRemainingEstimate().getAsDouble() > 0);
            assertTrue(build.toString().contains("background"), build.toString());
        }
        try (BartMachineBuild<?> build = CAUSAL.get("causal").start(20, LONG, 1)) {
            until(build, now -> now.iterations()[0] > 100);
            BuildProgress now = build.bartMachineProgress();
            assertEquals(List.of("propensity", "outcome"), now.models());
            assertTrue(now.numSamplesCompleted() == 0 && now.progress() > 0 && now.progress() < 0.5);
        }
        try (BartMachineBuild<?> build = KINDS.get("SEQUENTIAL").start(20, 10, 1)) {
            assertEquals(List.of("a vs later", "b vs later"), build.bartMachineProgress().models());
        }
        try (BartMachineBuild<?> build = KINDS.get("hurdle").start(20, 10, 1)) {
            assertEquals(List.of("zero", "positive"), build.bartMachineProgress().models());
        }
        try (BartMachineBuild<?> build = KINDS.get("PROBIT").start(20, 10, 2)) {
            BuildProgress now = build.bartMachineProgress();
            assertTrue(now.models().isEmpty() && now.iterations().length == 2 && now.numIterationsByModel().length == 1);
            assertEquals(1, now.iterationsByModel().columns());
        }
    }

    @Test
    void buildsThatNothingRefersTo() throws InterruptedException {
        long before = System.nanoTime();
        for (Kind kind : ALL.values()) {
            kind.start(20, LONG, 2); // the garbage collector frees it while it runs
        }
        for (int i = 0; i < 3; i++) {
            System.gc();
            Thread.sleep(50);
        }
        for (Kind kind : ALL.values()) {
            kind.start(20, LONG, 2).close();
        }
        cv(Y, b -> b, LONG, TWO).close();
        assertTrue(System.nanoTime() - before < 60_000_000_000L);
        try (SavedModel model = KINDS.get("hurdle").fit(5, 1)) { // the engine is as it was
            assertEquals(5, numDraws(model));
        }
    }

    @Test
    void mistakesAreFoundAtTheStart() {
        double[] few = new double[N];
        few[0] = 1;
        few[1] = 2;
        String message = assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineHurdleNoWait(X, few, BartOptions.defaults(), PLAIN, TWO)).getMessage();
        assertTrue(message.contains("at least 5 positive"), message); // which the engine finds
        ALL.forEach((name, kind) -> {
            String refused = assertThrows(IllegalArgumentException.class, () -> kind.start().run(kind.options(20, 10, 1), TWO.withProgress(share -> true)), name).getMessage();
            assertTrue(refused.contains("progress"), refused);
            BartOptions wrong = kind.options(20, 10, 1).toBuilder().alpha(-1).build();
            assertThrows(IllegalArgumentException.class, () -> kind.start().run(wrong, TWO), name);
        });
    }

    // ---- the convergence of the builds that show their draws

    private static BartOptions short30(int numBurnIn) {
        return BartOptions.builder().numTrees(10).numBurnIn(numBurnIn).numSamples(60).numChains(2).seed(3).build();
    }

    @Test
    void theConvergenceSoFar() {
        try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, Response.numeric(Y), short30(20), TWO.withVerbose(true)); BartModel model = build.bartMachineWait()) {
            BuildProgress[] now = new BuildProgress[1];
            String text = printed(() -> now[0] = build.bartMachineProgress());
            BuildConvergence seen = now[0].convergence().orElseThrow();
            assertEquals(List.of("f(x)", "sigma^2"), seen.diagnostics().stream().map(BuildConvergence.Quantity::quantity).toList());
            assertNull(seen.reason());
            assertEquals(List.of(50, 2, 30, 1), List.of(seen.numRows(), seen.numChains(), seen.numDrawsPerChain(), seen.every()));
            assertEquals(model.summaryValues().values().scalar("rhat"), seen.diagnostics().get(0).convergence().rhat());
            assertTrue(now[0].samplingError().getAsDouble() > 0);
            assertTrue(text.contains("Split R-hat (ESS): f(x) ") && text.contains("; 2 chains of 30 draws.\n"), text);
            assertTrue(text.contains("Sampling error of the mean prediction: 0.") && text.contains(" of the variance of y (2 chains).\n"), text);
            printed(() -> now[0] = build.bartMachineProgress(false));
            assertTrue(now[0].convergence().isEmpty() && now[0].samplingError().isEmpty());
        }
        try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, Response.numeric(Y), short30(LONG), TWO)) {
            BuildProgress now = build.bartMachineProgress();
            assertEquals("too few draws after the burn-in", now.convergence().orElseThrow().reason());
            assertTrue(now.samplingError().isEmpty());
            assertTrue(build.toString().contains("Split R-hat: not known (too few draws after the burn-in)."), build.toString());
        }
        try (BartMachineBuild<ExtendedModel> build = Bart.bartMachineOrdinalNoWait(X, CLASSES, LEVELS, short30(20), NONE, TWO); ExtendedModel model = build.bartMachineWait()) {
            BuildProgress now = build.bartMachineProgress();
            assertNotNull(model);
            assertEquals(List.of("f(x)"), now.convergence().orElseThrow().diagnostics().stream().map(BuildConvergence.Quantity::quantity).toList());
            assertTrue(now.samplingError().isEmpty() && !build.toString().contains("Sampling error"), build.toString());
        }
    }

    // ---- cross-validations

    private static final BartOptions CV = BartOptions.builder().numBurnIn(20).numSamples(30).numChains(1).seed(3).build();

    private static CvOptions.Builder settings() {
        return CvOptions.builder().numTreesCvs(4, 8).kCvs(1, 2).kFolds(2);
    }

    private static BartMachineBuild<CvFit<BartModel>> cv(double[] y, UnaryOperator<CvOptions.Builder> change, int numSamples, RunOptions run) {
        return Bart.bartMachineCVNoWait(X, Response.numeric(y), CV.toBuilder().numSamples(numSamples).build(), change.apply(settings()).build(), run);
    }

    private static <M extends SavedModel> void sameCv(Supplier<BartMachineBuild<CvFit<M>>> start, Supplier<CvFit<M>> fit) {
        try (BartMachineBuild<CvFit<M>> build = start.get(); CvFit<M> found = build.bartMachineWait(); CvFit<M> waited = fit.get()) {
            assertSame(found, build.bartMachineWait());
            sameResults(waited.cvStats(), found.cvStats());
            assertArrayEquals(waited.folds(), found.folds());
            assertEquals(waited.cvTrials() == null, found.cvTrials() == null);
            if (waited.cvTrials() != null) {
                sameResults(waited.cvTrials(), found.cvTrials());
            }
            assertEquals(waited.model() == null, found.model() == null);
            assertEquals(waited.extended() == null, found.extended() == null);
            SavedModel expected = waited.model() == null ? waited.extended() : waited.model();
            SavedModel model = found.model() == null ? found.extended() : found.model();
            assertArrayEquals(expected.toBytes(), model.toBytes());
            BuildProgress now = build.bartMachineProgress();
            assertEquals(1, now.progress());
            assertEquals(1, now.crossValidated().getAsDouble());
            assertEquals(numDraws(model), now.numSamplesCompleted());
            assertTrue(now.convergence().isEmpty());
        }
    }

    private static void sameRegressionCv(Response y, BartOptions options, UnaryOperator<CvOptions.Builder> change) {
        CvOptions c = change.apply(settings()).build();
        sameCv(() -> Bart.bartMachineCVNoWait(X, y, options, c, TWO), () -> Bart.bartMachineCV(X, y, options, c, TWO));
    }

    @Test
    void aCrossValidationGivesWhatOneThatWaitsGives() {
        Response y = Response.numeric(Y);
        Response varying = Response.numeric(VARYING);
        Response two = Response.classes(labels(Y, v -> v > 2.5 ? "high" : "low"));
        sameRegressionCv(y, CV, c -> c);
        sameRegressionCv(y, CV, c -> c.shareModels(false).sparseCvs(true, false));
        sameRegressionCv(y, CV.toBuilder().numChains(2).build(), c -> c.sampleKCvs(false, true));
        sameRegressionCv(y, CV, c -> c.search(CvOptions.Search.RANDOM).searchBudget(3).alphaCvs(0.5, 0.95));
        sameRegressionCv(y, CV, c -> c.search(CvOptions.Search.HALVING).searchBudget(3));
        sameRegressionCv(y, CV, c -> c.search(CvOptions.Search.BAYESOPT).searchBudget(4));
        sameRegressionCv(y, CV, c -> c.lossFunction(CvOptions.Loss.LOG_DENSITY));
        sameRegressionCv(two, CV, c -> c.lossFunction(CvOptions.Loss.MISCLASSIFICATION));
        // the number of draws of the last model can depend on the choice: by default it is 1500 if k is drawn, else 1000
        sameRegressionCv(two, BartOptions.builder().numBurnIn(20).numChains(1).seed(3).build(), c -> c.numTreesCvs(4).kCvs(2).sampleKCvs(true, false));
        // either kind is chosen
        sameRegressionCv(varying, CV, c -> c.heteroskedasticCvs(false, true));
        sameRegressionCv(y, CV, c -> c.heteroskedasticCvs(false, true));
        sameRegressionCv(varying, CV, c -> c.heteroskedastic(true).variancePriorSd(0.4));

        BartOptions log = CV.toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build();
        for (CvOptions c : List.of(settings().build(), settings().heteroskedasticCvs(false, true).build())) {
            Response positive = Response.numeric(row(i -> Math.exp(VARYING[i] / 5)));
            sameCv(() -> Bart.bartMachineExtendedCVNoWait(X, positive, log, c, TWO), () -> Bart.bartMachineExtendedCV(X, positive, log, c, TWO));
        }
        for (CvOptions c : List.of(settings().build(), settings().search(CvOptions.Search.RANDOM).searchBudget(3).build())) {
            sameCv(() -> Bart.bartMachineCVNoWait(X, CLASSES, LEVELS, CV, NONE, c, TWO), () -> Bart.bartMachineCV(X, CLASSES, LEVELS, CV, NONE, c, TWO));
        }
        Response classes = Response.classes(CLASSES);
        for (MulticlassOptions m : List.of(MulticlassOptions.defaults(), MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.SEQUENTIAL).build())) {
            sameCv(() -> Bart.bartMachineMulticlassCVNoWait(X, classes, CV, m, settings().build(), TWO), () -> Bart.bartMachineMulticlassCV(X, classes, CV, m, settings().build(), TWO));
        }
    }

    @Test
    void aStoppedCrossValidation() throws InterruptedException {
        List<BartMachineBuild<CvFit<BartModel>>> made = new java.util.ArrayList<>();
        assertEquals("bartMachine cross-validates in the background...\n", printed(() -> made.add(cv(Y, c -> c, LONG, TWO.withVerbose(true)))));
        printed(() -> {
            BuildProgress now = made.get(0).bartMachineProgress();
            assertTrue(now.crossValidated().getAsDouble() < 1 && now.numSamplesCompleted() == 0);
            noModel("during the cross-validation", made.get(0));
        });
        noModel("during the cross-validation", cv(VARYING, c -> c.heteroskedasticCvs(false, true), LONG, TWO)); // neither kind was chosen yet
        // few and short chains in the folds, so that the last model is the long one
        try (BartMachineBuild<CvFit<BartModel>> build = cv(Y, c -> c.cvChainShare(0.0001), LONG, TWO); CvFit<BartModel> fit = stopAfterSamples(build)) {
            int samples = fit.model().numDraws();
            assertTrue(samples >= 5 && samples < LONG);
            assertEquals(12, fit.cvStats().get("k").length);
            try (BartModel shorter = Bart.bartMachine(X, Response.numeric(Y), best(fit, samples), TWO)) {
                assertArrayEquals(shorter.toBytes(), fit.model().toBytes());
            }
        }
        try (BartMachineBuild<CvFit<BartModel>> build = cv(VARYING, c -> c.cvChainShare(0.0001).heteroskedastic(true).numVarianceTrees(5), LONG, TWO);
                CvFit<BartModel> fit = stopAfterSamples(build)) {
            assertNull(fit.model());
            int samples = fit.extended().numDraws();
            assertTrue(samples >= 5 && samples < LONG);
            try (ExtendedModel shorter = Bart.bartMachineExtended(X, Response.numeric(VARYING), best(fit, samples),
                    ExtendedOptions.builder().heteroskedastic(true).numVarianceTrees(5).build(), TWO)) {
                assertArrayEquals(shorter.toBytes(), fit.extended().toBytes());
            }
        }
    }

    private static BartOptions best(CvFit<?> fit, int numSamples) {
        Results stats = fit.cvStats();
        return CV.toBuilder().numSamples(numSamples).numTrees((int) stats.get("num_trees")[0]).k(stats.get("k")[0]).nu(stats.get("nu")[0]).q(stats.get("q")[0])
                .alpha(stats.get("alpha")[0]).build();
    }

    @Test
    void mistakesInACrossValidationAreFoundAtTheStart() {
        Response two = Response.classes(labels(Y, v -> v > 2.5 ? "high" : "low"));
        assertThrows(IllegalArgumentException.class, () -> cv(Y, c -> c.kCvs(-1), 30, TWO));
        assertThrows(IllegalArgumentException.class, () -> cv(Y, c -> c, 30, TWO.withProgress(share -> true)));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineCVNoWait(X, Response.classes(CLASSES), CV, settings().build(), TWO));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineCVNoWait(X, two, CV, settings().lossFunction(CvOptions.Loss.LOG_DENSITY).build(), TWO));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineMulticlassCVNoWait(X, Response.classes(CLASSES), CV, MulticlassOptions.defaults(),
                settings().search(CvOptions.Search.RANDOM).build(), TWO));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineExtendedCVNoWait(X, Response.numeric(Y), CV, settings().heteroskedasticCvs(false, true).build(), TWO));
    }
}
