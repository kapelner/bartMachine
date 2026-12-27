package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.DoubleStream;
import java.util.stream.IntStream;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * The log-linear models (Murray 2021), counts and {@link MulticlassOptions.Method#LOGIT}, against what R gives (bindings/reference/log_linear,
 * make_log_linear_reference.R): the bytes of the files, every number exactly and R's texts.
 */
class LogLinearTest {
    static final Path DIRECTORY = Reference.DIRECTORY.resolve("log_linear");
    static final RunOptions TWO = RunOptions.threads(2);
    static Map<String, List<String>> data;

    @BeforeAll
    static void read() throws IOException {
        data = WrapperTest.csvOf(DIRECTORY.resolve("data.csv"));
        MulticlassTest.read();
    }

    private static double[] column(String name) {
        return data.get(name).stream().mapToDouble(Double::parseDouble).toArray();
    }

    /** The covariates; with holes, x2 is missing in the rows 0, 3, 6, ... */
    private static DataTable table(int rows, boolean holes) {
        double[] x2 = column("x2");
        for (int i = 0; holes && i < x2.length; i += 3) {
            x2[i] = Double.NaN;
        }
        return DataTable.builder().numbers("x1", Arrays.copyOf(column("x1"), rows)).numbers("x2", Arrays.copyOf(x2, rows))
                .factor("g", data.get("g").subList(0, rows), List.of("a", "b", "c")).build();
    }

    private static BartOptions.Builder settings() {
        return BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7);
    }

    private static MulticlassOptions.Builder logitBuilder() {
        return MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.LOGIT);
    }

    private static Map<String, double[]> numbers(String name) throws IOException {
        Map<String, double[]> out = new LinkedHashMap<>();
        for (String line : Files.readAllLines(DIRECTORY.resolve(name + ".txt"))) {
            String[] fields = line.split(" ");
            out.put(fields[0], Arrays.stream(fields, 1, fields.length).mapToDouble(WrapperTest::parse).toArray());
        }
        return out;
    }

    private static void sameText(String name, String text) {
        String masked = text.replaceAll("built in [0-9.]+ secs", "built in <time> secs").replaceAll("\n+$", "");
        assertEquals(String.join("\n", StudiesTest.textOf(DIRECTORY.resolve("messages.txt"), name)).replaceAll("\n+$", ""), masked, name);
    }

    /** Every result {@code <prefix><what>} of the reference is that of the function. */
    private static void same(Map<String, double[]> want, String prefix, Function<String, double[]> got) {
        List<String> names = want.keySet().stream().filter(key -> key.startsWith(prefix)).toList();
        assertFalse(names.isEmpty(), prefix);
        for (String name : names) {
            assertArrayEquals(want.get(name), got.apply(name.substring(prefix.length())), name);
        }
    }

    private static void assertMessage(String part, Runnable action) {
        String message = assertThrows(IllegalArgumentException.class, action::run).getMessage();
        assertTrue(message.contains(part), message);
    }

    @ParameterizedTest
    @ValueSource(strings = {"poisson", "negative_binomial", "poisson_missing"})
    void countsAreRs(String name) throws IOException {
        boolean negativeBinomial = name.equals("negative_binomial"), holes = name.equals("poisson_missing");
        Map<String, double[]> want = numbers(name);
        byte[] file = Files.readAllBytes(DIRECTORY.resolve(name + ".bart"));
        BartOptions options = !holes ? settings().build() : settings().useMissingData(true).missingIndicators(true).k(3).covPriorVec(1, 2, 1, 1, 1, 1)
                .interactionConstraints(List.of(List.of("x1"), List.of("x2", "g"))).build();
        WrapperOptions.Builder w = WrapperOptions.builder();
        if (negativeBinomial) {
            w.family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).priorSd(0.7).dispersionPrior(4, 2).confLevel(0.9);
        }
        if (!holes) {
            w.exposure(column("exposure"));
        }
        double[] y = column(negativeBinomial ? "y_nb" : "y_poisson");
        DataTable first = table(10, holes);
        try (WrapperModel one = Bart.bartMachineCount(table(80, holes), y, options, w.build(), RunOptions.threads(1));
                WrapperModel four = Bart.bartMachineCount(table(80, holes), y, options, w.build().toBuilder().build(), RunOptions.threads(4));
                WrapperModel loaded = assertInstanceOf(WrapperModel.class, Bart.bartMachineLoad(DIRECTORY.resolve(name + ".bart")))) {
            sameText(name + ".loaded", loaded.summary());
            assertTrue(loaded.fitResults().names().isEmpty());
            for (WrapperModel model : List.of(one, four)) {
                sameText(name + ".fit", model.summary());
                Results fitted = model.fitResults();
                assertEquals(negativeBinomial ? List.of("dispersion_trace") : List.of(), fitted.names());
                if (negativeBinomial) {
                    assertEquals(101, fitted.matrix("dispersion_trace").rows());
                    assertArrayEquals(want.get("dispersion_trace"), fitted.get("dispersion_trace"));
                }
            }
            for (WrapperModel model : List.of(one, four, loaded)) {
                assertEquals(ModelKind.COUNT, model.kind());
                assertEquals("count", model.kind().label());
                assertArrayEquals(file, model.toBytes());
                double[] exposure = holes ? null : Arrays.copyOf(column("exposure"), 10);
                same(want, "expected.", model.predictCount(first, exposure, negativeBinomial ? 0.9 : 0.95, true, 2)::get);
                Results rates = model.predictCount(first, null, 0.8, false, TWO);
                assertFalse(rates.has("mean_draws"));
                same(want, "rates.", rates::get);
                Results summary = model.summaryValues();
                same(want, "summary.", what -> summary.get(what.equals("n") ? "num_rows" : what));
                assertEquals(negativeBinomial ? 1 : 0, summary.scalar("negative_binomial"));
                assertArrayEquals(want.getOrDefault("dispersion", new double[0]), summary.get("dispersion"));
            }
        }
    }

    @Test
    void oneExposureStandsForAllRowsAndRefusals() throws IOException {
        DataTable x = table(80, false), first = table(10, false);
        double[] y = column("y_poisson"), exposure = column("exposure"), tens = new double[10];
        Arrays.fill(tens, 10);
        try (WrapperModel model = (WrapperModel) Bart.bartMachineLoad(DIRECTORY.resolve("poisson.bart"))) {
            assertArrayEquals(model.predictCount(first, tens, 0.95, false, 1).get("pi_upper"), model.predictCount(first, new double[] {10}, 0.95, false, 1).get("pi_upper"));
            assertMessage("exposure must be positive", () -> model.predictCount(first, new double[] {0}, 0.95, false, 1));
            assertMessage("rows", () -> model.predictCount(first, new double[2], 0.95, false, 1));
            assertMessage("another kind", () -> model.predictHurdle(first, 0.95, null, false, 1));
        }
        WrapperOptions defaults = WrapperOptions.defaults();
        BartOptions options = settings().build();
        assertMessage("whole numbers", () -> Bart.bartMachineCount(x, Arrays.stream(y).map(v -> v + 0.5).toArray(), options, defaults, TWO));
        assertMessage("not negative", () -> Bart.bartMachineCount(x, Arrays.stream(y).map(v -> -v).toArray(), options, defaults, TWO));
        assertMessage("All counts are 0", () -> Bart.bartMachineCount(x, new double[80], options, defaults, TWO));
        assertMessage("rows", () -> Bart.bartMachineCount(x, new double[79], options, defaults, TWO));
        assertMessage("missing", () -> Bart.bartMachineCount(table(80, true), y, options, defaults, TWO));
        for (Map.Entry<String, WrapperOptions> bad : Map.of(
                "exposure must be positive", WrapperOptions.builder().exposure(Arrays.stream(exposure).map(v -> -v).toArray()).build(),
                "the exposure has 79 values", WrapperOptions.builder().exposure(new double[79]).build(),
                "prior_sd", WrapperOptions.builder().priorSd(0).build(),
                "dispersion_prior", WrapperOptions.builder().dispersionPrior(0, 3).build()).entrySet()) {
            assertMessage(bad.getKey(), () -> Bart.bartMachineCount(x, y, options, bad.getValue(), TWO));
        }
        for (Map.Entry<String, BartOptions> bad : Map.of("does not support sample_k", settings().sampleK(true).build(),
                "does not support num_warm_start", settings().numWarmStart(5).build(),
                "does not support dispersed_starts", settings().dispersedStarts(true).build(),
                "q is for the error variance", settings().q(0.99).build()).entrySet()) {
            assertMessage(bad.getKey(), () -> Bart.bartMachineCount(x, y, bad.getValue(), defaults, TWO));
        }
        assertThrows(BartInterruptedException.class, () -> Bart.bartMachineCount(x, y, options, defaults, TWO.withProgress(share -> false)));
    }

    @Test
    void logitIsRs() throws IOException {
        Map<String, double[]> want = numbers("logit");
        byte[] file = Files.readAllBytes(DIRECTORY.resolve("logit.bart"));
        DataTable x = MulticlassTest.table(0, MulticlassTest.rows()), first = MulticlassTest.table(0, 10);
        String[] y = MulticlassTest.y();
        Response response = Response.classes(y);
        BartOptions options = settings().build();
        MulticlassOptions logit = logitBuilder().build();
        sameText("logit.messages", StudiesTest.printed(() -> Bart.bartMachineMulticlass(x, response, options, logit, TWO.withVerbose(true)).close())[0]);
        HeldOutData test = HeldOutData.of(x, IntStream.range(0, y.length).mapToObj(i -> y[y.length - 1 - i]).toArray(String[]::new));
        try (MulticlassModel one = Bart.bartMachineMulticlass(x, response, options, logit, RunOptions.threads(1));
                MulticlassModel four = Bart.bartMachineMulticlass(x, response, options, logit, RunOptions.threads(4));
                MulticlassModel loaded = assertInstanceOf(MulticlassModel.class, Bart.bartMachineLoad(DIRECTORY.resolve("logit.bart")))) {
            sameText("logit.loaded", loaded.summary());
            for (MulticlassModel model : List.of(one, four)) {
                sameText("logit.fit", model.summary());
                same(want, "fit.", model.fitResults()::get);
                ConvergenceDiagnostics d = model.bartMachineConvergenceDiagnostics(x, new ConvergenceOptions(5, null, 1.01, 0.1, 0.5, 1.96, 10), 2);
                sameText("logit.convergence", d.text());
                same(want, "convergence.", d.values()::get);
            }
            for (MulticlassModel model : List.of(one, four, loaded)) {
                assertEquals(MulticlassOptions.Method.LOGIT, model.method());
                assertEquals(ModelKind.MULTICLASS_LOGIT, Bart.kindOf(model.toBytes()));
                assertArrayEquals(file, model.toBytes());
                assertArrayEquals(want.get("probabilities.mean"), model.predict(first, 2).toArray());
                assertArrayEquals(want.get("probabilities.draws"),
                        model.bartMachineGetPosterior(first, 2).values().stream().flatMapToDouble(m -> Arrays.stream(m.toArray())).toArray());
                assertArrayEquals(want.get("credible_intervals"), model.calcCredibleIntervals(first, 0.95, 2).values().stream()
                        .flatMapToDouble(i -> DoubleStream.concat(Arrays.stream(i.lower()), Arrays.stream(i.upper()))).toArray());
                for (boolean trees : new boolean[] {false, true}) {
                    MulticlassImportance importance = model.investigateVarImportance(trees ? CountType.TREES : CountType.SPLITS);
                    assertArrayEquals(want.get(trees ? "importance_trees.by_forest" : "importance.by_forest"), importance.byForest().toArray());
                    assertArrayEquals(want.get(trees ? "importance_trees.mean" : "importance.mean"), importance.mean());
                    assertEquals(List.of("hi", "lo", "mid"), importance.forests());
                }
                Map<String, Matrix> averages = model.pdPlot(x, "x1", want.get("pd.values"), 0.95, false, 2).averages();
                assertArrayEquals(want.get("pd.draws"), averages.values().stream().flatMapToDouble(m -> Arrays.stream(m.toArray())).toArray());
                same(want, "errors.", model.summaryValues(test).values()::get);
            }
        }
        PermutationTest t = MulticlassModel.covImportanceTest(x, response, options, logit, List.of("g"), 7, TWO);
        assertArrayEquals(want.get("test_g.fit"), new double[] {t.fit()});
        assertArrayEquals(want.get("test_g.permuted_fits"), t.permutedFits());
        assertArrayEquals(want.get("test_g.p_value"), new double[] {t.pValue()});
    }

    @Test
    void crossValidationOfLogitIsRs() throws IOException {
        Map<String, double[]> want = numbers("logit");
        DataTable x = MulticlassTest.table(0, MulticlassTest.rows());
        Response response = Response.classes(MulticlassTest.y());
        MulticlassOptions logit = logitBuilder().build();
        int[] folds = Arrays.stream(want.get("cv.folds")).mapToInt(v -> (int) v - 1).toArray();
        CvOptions cv = CvOptions.builder().numTreesCvs(5, 10).kFolds(3).foldsVec(folds).build();
        String said = StudiesTest.printed(() -> Bart.bartMachineMulticlassCV(x, response, settings().build(), logit, cv, TWO.withVerbose(true)).close())[0];
        String messages = String.join("\n", StudiesTest.textOf(DIRECTORY.resolve("messages.txt"), "logit.cv"));
        assertTrue(said.startsWith(messages), said);
        try (CvFit<MulticlassModel> fit = Bart.bartMachineMulticlassCV(x, response, settings().build(), logit, cv, TWO)) {
            assertEquals(MulticlassOptions.Method.LOGIT, fit.model().method());
            assertArrayEquals(new double[] {1, 2, 3.5}, Arrays.stream(fit.cvStats().get("k")).distinct().sorted().toArray());
            double[] mean = fit.model().predict(MulticlassTest.table(0, 10), 2).toArray();
            same(want, "cv.", what -> switch (what) {
                case "folds" -> Arrays.stream(fit.folds()).mapToDouble(v -> v + 1).toArray();
                case "mean" -> mean;
                default -> fit.cvStats().get(what);
            });
        }
        for (Map.Entry<String, BartOptions> bad : Map.of("does not support sample_k", settings().sampleK(true).build(),
                "does not support num_warm_start", settings().numWarmStart(5).build(),
                "does not support dispersed_starts", settings().dispersedStarts(true).build()).entrySet()) {
            assertMessage(bad.getKey(), () -> Bart.bartMachineMulticlass(x, response, bad.getValue(), logit, TWO));
            assertMessage(bad.getKey(), () -> Bart.bartMachineMulticlassCV(x, response, bad.getValue(), logit, cv, TWO));
        }
        assertMessage("only", () -> Bart.bartMachineMulticlass(x, response, settings().build(), logitBuilder().referenceClass("lo").build(), TWO));
        assertMessage("only", () -> Bart.bartMachineMulticlass(x, response, settings().build(), logitBuilder().classOrder(List.of("lo", "hi")).build(), TWO));
    }
}
