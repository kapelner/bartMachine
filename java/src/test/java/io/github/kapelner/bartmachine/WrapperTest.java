package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

/** The models built on the fits against bindings/reference/wrappers: the same bytes and every number, exactly. */
class WrapperTest {
    static final Path DIRECTORY = Reference.DIRECTORY.resolve("wrappers");
    static Map<String, List<String>> data;
    static List<String> levels;
    static BartOptions options;
    static int numTimePoints;
    static double[][] histories;

    @BeforeAll
    static void read() throws IOException {
        data = csv("data.csv");
        levels = data.get("g").stream().distinct().sorted().toList();
        BartOptions.Builder o = BartOptions.builder();
        for (String line : Files.readAllLines(DIRECTORY.resolve("options.txt"))) {
            String[] setting = line.split("[= ]");
            int value = Integer.parseInt(setting[1]);
            switch (setting[0]) {
                case "num_trees" -> o.numTrees(value);
                case "num_burn_in" -> o.numBurnIn(value);
                case "num_samples" -> o.numSamples(value);
                case "num_chains" -> o.numChains(value);
                case "seed" -> o.seed(value);
                case "sparse" -> o.sparse(value != 0);
                case "sample_k" -> o.sampleK(value < 0 ? null : value != 0);
                case "num_time_points" -> numTimePoints = value;
                default -> throw new AssertionError("unknown option " + line);
            }
        }
        options = o.build();
        int n = data.get("x1").size();
        List<List<Double>> times = new ArrayList<>();
        for (int i = 0; i < n; i++) {
            times.add(new ArrayList<>());
        }
        Map<String, List<String>> events = csv("event_times.csv");
        for (int k = 0; k < events.get("subject").size(); k++) {
            times.get(Integer.parseInt(events.get("subject").get(k)) - 1).add(Double.parseDouble(events.get("time").get(k)));
        }
        histories = times.stream().map(h -> h.stream().mapToDouble(Double::doubleValue).toArray()).toArray(double[][]::new);
    }

    static Map<String, List<String>> csv(String file) throws IOException {
        return csvOf(DIRECTORY.resolve(file));
    }

    static Map<String, List<String>> csvOf(Path path) throws IOException {
        List<String> lines = Files.readAllLines(path);
        String[] names = lines.get(0).split(",");
        Map<String, List<String>> out = new LinkedHashMap<>();
        for (String name : names) {
            out.put(name, new ArrayList<>());
        }
        for (String line : lines.subList(1, lines.size())) {
            String[] fields = line.split(",", -1);
            for (int j = 0; j < names.length; j++) {
                out.get(names[j]).add(fields[j]);
            }
        }
        return out;
    }

    static double[] numbers(String name, int from, int to) {
        return data.get(name).subList(from, to).stream().mapToDouble(Double::parseDouble).toArray();
    }

    static int rows() {
        return data.get("x1").size();
    }

    static DataTable table(int from, int to) {
        return DataTable.builder().numbers("x1", numbers("x1", from, to)).numbers("x2", numbers("x2", from, to))
                .factor("g", data.get("g").subList(from, to), levels).build();
    }

    static double parse(String v) {
        return switch (v) {
            case "inf" -> Double.POSITIVE_INFINITY;
            case "-inf" -> Double.NEGATIVE_INFINITY;
            case "nan" -> Double.NaN;
            default -> Double.parseDouble(v);
        };
    }

    /** label.name to numbers */
    static Map<String, double[]> predictions(String kind) throws IOException {
        Map<String, double[]> out = new LinkedHashMap<>();
        for (String line : Files.readAllLines(DIRECTORY.resolve(kind + "_predictions.txt"))) {
            String[] fields = line.split(" ");
            double[] values = Arrays.stream(fields, 1, fields.length).mapToDouble(WrapperTest::parse).toArray();
            if (fields[0].endsWith(".record_time")) {
                // the reference files hold record_time as the C interface gives it, from 1; the package gives it from 0
                values = Arrays.stream(values).map(v -> v - 1).toArray();
            }
            out.put(fields[0], values);
        }
        return out;
    }

    static WrapperOptions wrapperOptions(String kind) {
        WrapperOptions.Builder w = WrapperOptions.builder();
        if (kind.equals("survival") || kind.equals("competing_risks")) {
            w.numTimePoints(numTimePoints);
        }
        return w.build();
    }

    static int[] codes(String name) {
        return data.get(name).stream().mapToInt(Integer::parseInt).toArray();
    }

    static WrapperModel fit(String kind, BartOptions options, WrapperOptions w, RunOptions run) {
        int n = rows();
        DataTable x = table(0, n);
        return switch (kind) {
            case "causal" -> Bart.bartMachineCausal(x, numbers("treatment", 0, n), numbers("y", 0, n), options, w, run);
            case "survival" -> Bart.bartMachineSurvival(x, numbers("time", 0, n), codes("event"), options, w, run);
            case "competing_risks" -> Bart.bartMachineCompetingRisks(x, numbers("time", 0, n), codes("cause"), options, w, run);
            case "recurrent" -> Bart.bartMachineRecurrent(x, histories, numbers("end_time", 0, n), options, w, run);
            case "hurdle" -> Bart.bartMachineHurdle(x, numbers("y_hurdle", 0, n), options, w, run);
            default -> throw new AssertionError(kind);
        };
    }

    /** Every result of the model's predictions, by the labels of the file. */
    static Map<String, Results> predict(WrapperModel model, int numThreads) {
        DataTable first = table(0, 10);
        Map<String, Results> out = new LinkedHashMap<>();
        switch (model.kind()) {
            case CAUSAL -> out.put("effects", model.predictCausal(first, null, 0.95, numThreads));
            case SURVIVAL, COMPETING_RISKS -> {
                out.put("curves", model.predictSurvival(first, Double.NaN, 0.95, numThreads));
                out.put("hazard_ratio", model.bartMachineHazardRatio(first, table(10, 20), 1, 0.95, numThreads));
            }
            case RECURRENT -> out.put("recurrent",
                    model.predictRecurrent(first, Arrays.copyOf(histories, 10), numbers("end_time", 0, 10), 0.95, numThreads));
            case HURDLE -> out.put("hurdle", model.predictHurdle(first, 0.95, null, false, numThreads));
            default -> throw new AssertionError(model.kind());
        }
        return out;
    }

    static void checkPredictions(String kind, WrapperModel model, int numThreads) throws IOException {
        Map<String, double[]> expected = predictions(kind);
        List<String> seen = new ArrayList<>();
        for (Map.Entry<String, Results> e : predict(model, numThreads).entrySet()) {
            for (String name : e.getValue().names()) {
                String label = e.getKey() + "." + name;
                assertTrue(expected.containsKey(label), label + " is not in the file");
                assertArrayEquals(expected.get(label), e.getValue().get(name), label);
                seen.add(label);
            }
        }
        assertEquals(List.copyOf(expected.keySet()), seen);
    }

    @Test
    void sparseIsOffByDefaultForCausalEffectsOnly() throws IOException {
        assertNull(BartOptions.builder().build().sparse());
        for (String kind : List.of("causal", "hurdle")) {
            byte[] unset = bytes(kind, null);
            assertArrayEquals(Files.readAllBytes(DIRECTORY.resolve(kind + ".bart")), bytes(kind, true));
            assertArrayEquals(unset, bytes(kind, !kind.equals("causal")));
            assertFalse(Arrays.equals(unset, bytes(kind, kind.equals("causal"))));
        }
    }

    @Test
    void theSparsePriorForTheCovariatesOnly() throws IOException {
        WrapperOptions only = WrapperOptions.builder().sparseCovariatesOnly(true).build();
        byte[] expected = Files.readAllBytes(DIRECTORY.resolve("causal_sparse_covariates_only.bart"));
        for (int threads : new int[] {1, 4}) {
            try (WrapperModel model = fit("causal", options, only, RunOptions.threads(threads))) {
                assertArrayEquals(expected, model.toBytes());
            }
        }
        try (WrapperModel model = (WrapperModel) Bart.bartMachineLoad(DIRECTORY.resolve("causal_sparse_covariates_only.bart"))) {
            checkPredictions("causal_sparse_covariates_only", model, 1);
        }
        try (WrapperModel model = fit("causal", options.toBuilder().sparse(null).build(), only, RunOptions.threads(1))) {
            assertArrayEquals(expected, model.toBytes()); // sparse need not be given
        }
        assertTrue(assertThrows(IllegalArgumentException.class, () -> fit("causal", options.toBuilder().sparse(false).build(), only, RunOptions.threads(1)))
                .getMessage().contains("cannot be combined with sparse = FALSE"));
        assertTrue(assertThrows(IllegalArgumentException.class, () -> fit("causal", options.toBuilder().covPriorVec(1, 1, 1).build(),
                WrapperOptions.builder().sparseCovariatesOnly(true).addedWeights(1, 1).build(), RunOptions.threads(1)))
                .getMessage().contains("of the covariates only"));
    }

    private static byte[] bytes(String kind, Boolean sparse) {
        try (WrapperModel model = fit(kind, options.toBuilder().sparse(sparse).build(), wrapperOptions(kind), RunOptions.threads(1))) {
            return model.toBytes();
        }
    }

    @ParameterizedTest
    @CsvSource({"causal,1", "causal,4", "survival,1", "survival,4", "competing_risks,1", "competing_risks,4", "recurrent,1", "recurrent,4",
        "hurdle,1", "hurdle,4"})
    void aFitIsTheReference(String kind, int numThreads, @TempDir Path directory) throws IOException {
        AtomicInteger calls = new AtomicInteger();
        try (WrapperModel model = fit(kind, options, wrapperOptions(kind), RunOptions.threads(numThreads).withProgress(share -> {
            calls.incrementAndGet();
            return true;
        }))) {
            assertTrue(calls.get() > 0);
            assertEquals(kind, model.kind().label());
            byte[] expected = Files.readAllBytes(DIRECTORY.resolve(kind + ".bart"));
            assertArrayEquals(expected, model.toBytes());
            Path file = directory.resolve("mod\u00e8le.bart");
            model.bartMachineSave(file);
            assertArrayEquals(expected, Files.readAllBytes(file));
            assertEquals(Files.readString(DIRECTORY.resolve("summary_" + kind + "_fit.txt")), model.summary());
            Results fitted = model.fitResults();
            assertEquals(kind.equals("hurdle"), fitted.names().isEmpty());
            if (kind.equals("causal")) {
                assertArrayEquals(new long[] {rows(), 100}, fitted.array("cate_draws").dims());
                assertEquals(rows(), fitted.matrix("cate_draws").rows());
            } else if (!kind.equals("hurdle")) {
                assertTrue(fitted.has("record_subject"));
                assertEquals(0.0, fitted.get("record_time")[0], 0.0); // the first record of the first subject is at times[0]
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"causal", "survival", "competing_risks", "recurrent", "hurdle"})
    void theFileOfTheReferenceGivesEveryNumber(String kind) throws IOException {
        Path file = DIRECTORY.resolve(kind + ".bart");
        assertEquals(kind, Bart.kindOf(Files.readAllBytes(file)).label());
        try (SavedModel saved = Bart.bartMachineLoad(file)) {
            WrapperModel model = assertInstanceOf(WrapperModel.class, saved);
            checkPredictions(kind, model, 1);
            checkPredictions(kind, model, 4);
            assertArrayEquals(Files.readAllBytes(file), model.toBytes());
            assertTrue(model.fitResults().names().isEmpty());
            assertEquals(Files.readString(DIRECTORY.resolve("summary_" + kind + "_loaded.txt")), model.summary());
            Results summary = model.summaryValues();
            assertEquals(0.95, summary.scalar("conf_level"));
            assertEquals(List.of(new TrainingColumn("x1", List.of()), new TrainingColumn("x2", List.of()), new TrainingColumn("g", levels)),
                    model.trainingColumns());
            assertEquals(List.of("x1", "x2", "g_a", "g_b", "g_c"), model.featureNames());
            assertEquals(100, model.numDraws());
            assertFalse(model.useMissingData());
            assertEquals(10, model.numTrees(model.roles().get(0)));
            assertNull(model.eventLevel());
            assertTrue(model.toString().contains(kind));
        }
    }

    @Test
    void theSummaryOfACausalModel() throws IOException {
        try (WrapperModel model = (WrapperModel) Bart.bartMachineLoad(DIRECTORY.resolve("causal.bart"))) {
            Results summary = model.summaryValues();
            assertEquals(List.of("outcome", "propensity"), model.roles());
            Matrix estimates = summary.matrix("estimates");
            assertEquals(3, estimates.rows());
            assertEquals(4, estimates.columns());
            assertEquals(100, summary.get("ate_draws").length);
            assertThrows(IllegalArgumentException.class, () -> summary.get("nothing"));
            assertThrows(IllegalArgumentException.class, () -> summary.scalar("ate_draws"));
            assertThrows(IllegalArgumentException.class, () -> model.numTrees("nothing"));
        }
    }

    @Test
    void refusals() throws IOException {
        int n = rows();
        try (WrapperModel causal = (WrapperModel) Bart.bartMachineLoad(DIRECTORY.resolve("causal.bart"))) {
            // a function of another kind
            assertThrows(IllegalArgumentException.class, () -> causal.predictHurdle(table(0, 10), 0.95, null, false, 1));
            assertThrows(IllegalArgumentException.class, () -> causal.predictSurvival(table(0, 10), Double.NaN, 0.95, 1));
            // new data without a training column
            DataTable without = DataTable.builder().numbers("x1", numbers("x1", 0, 10)).numbers("x2", numbers("x2", 0, 10)).build();
            assertThrows(IllegalArgumentException.class, () -> causal.predictCausal(without, null, 0.95, 1));
            causal.close();
            assertThrows(IllegalStateException.class, causal::summary);
            assertThrows(IllegalStateException.class, causal::summary);
            causal.close();
        }
        try (WrapperModel survival = (WrapperModel) Bart.bartMachineLoad(DIRECTORY.resolve("survival.bart"))) {
            assertThrows(IllegalArgumentException.class, () -> survival.bartMachineHazardRatio(table(0, 10), table(10, 20), 3, 0.95, 1));
        }
        // a file of another kind
        byte[] regression = Files.readAllBytes(Reference.DIRECTORY.resolve("regression/model.bart"));
        assertThrows(IllegalArgumentException.class, () -> WrapperModel.fromBytes(regression));
        assertThrows(IllegalArgumentException.class, () -> BartModel.fromBytes(Files.readAllBytes(DIRECTORY.resolve("hurdle.bart"))));
        assertInstanceOf(BartModel.class, Bart.fromBytes(regression)).close();
        byte[] hurdle = Files.readAllBytes(DIRECTORY.resolve("hurdle.bart"));
        assertThrows(IllegalArgumentException.class, () -> WrapperModel.fromBytes(Arrays.copyOf(hurdle, hurdle.length - 1)));
        // a missing value without useMissingData
        double[] x1 = numbers("x1", 0, n);
        x1[3] = Double.NaN;
        DataTable missing = DataTable.builder().numbers("x1", x1).numbers("x2", numbers("x2", 0, n)).factor("g", data.get("g"), levels).build();
        assertThrows(IllegalArgumentException.class,
                () -> Bart.bartMachineHurdle(missing, numbers("y_hurdle", 0, n), options, WrapperOptions.defaults(), RunOptions.threads(1)));
        // bad options
        assertThrows(IllegalArgumentException.class, () -> fit("survival", options, WrapperOptions.builder().numTimePoints(1).build(),
                RunOptions.threads(1)));
        assertThrows(IllegalArgumentException.class, () -> fit("causal", options, WrapperOptions.builder().confLevel(2).build(),
                RunOptions.threads(1)));
        assertThrows(IllegalArgumentException.class, () -> fit("hurdle", options.toBuilder().numTrees(0).build(), WrapperOptions.defaults(),
                RunOptions.threads(1)));
        // event codes, as R checks them
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineSurvival(table(0, n), numbers("time", 0, n), codes("cause"), options,
                WrapperOptions.defaults(), RunOptions.threads(1)));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineCompetingRisks(table(0, n), numbers("time", 0, n), codes("event"),
                options, WrapperOptions.defaults(), RunOptions.threads(1)));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineHurdle(table(0, n), numbers("y_hurdle", 0, 10), options,
                WrapperOptions.defaults(), RunOptions.threads(1)));
    }

    @Test
    void aProgressFunctionStopsAFit() {
        assertThrows(BartInterruptedException.class, () -> fit("hurdle", options, WrapperOptions.defaults(),
                RunOptions.threads(1).withProgress(share -> false)));
    }

    @Test
    void theOptionsReachTheEngine() {
        byte[] reference;
        try (WrapperModel model = fit("causal", options, WrapperOptions.defaults(), RunOptions.threads(1))) {
            reference = model.toBytes();
        }
        int n = rows();
        double[] scores = new double[n];
        Arrays.fill(scores, 0.5);
        List<WrapperOptions> variants = List.of(WrapperOptions.builder().propensity(WrapperOptions.Propensity.NONE).build(),
                WrapperOptions.builder().propensityScores(scores).build(),
                WrapperOptions.builder().overlapRule(WrapperOptions.OverlapRule.CHISQ).overlapCut(0.1).excludeFlagged(true).build(),
                WrapperOptions.builder().confLevel(0.9).build());
        for (WrapperOptions w : variants) {
            try (WrapperModel model = fit("causal", options, w, RunOptions.threads(1))) {
                assertFalse(Arrays.equals(reference, model.toBytes()));
                if (w.confLevel() == 0.9) {
                    assertEquals(0.9, model.summaryValues().scalar("conf_level"));
                }
            }
        }
        BartOptions weighted = options.toBuilder().covPriorVec(1, 1, 1).build();
        try (WrapperModel equal = fit("causal", weighted, WrapperOptions.defaults(), RunOptions.threads(1));
                WrapperModel model = fit("causal", weighted, WrapperOptions.builder().addedWeights(5, 1).build(), RunOptions.threads(1))) {
            assertFalse(Arrays.equals(equal.toBytes(), model.toBytes()));
        }
        try (WrapperModel model = fit("causal", options, WrapperOptions.builder().propensityScores(scores).build(), RunOptions.threads(1))) {
            assertEquals(List.of("outcome"), model.roles());
            assertEquals(10, model.predictCausal(table(0, 10), Arrays.copyOf(scores, 10), 0.95, 1).get("cate_mean").length);
        }
        // the interaction groups may name the columns that a model adds
        try (WrapperModel model = fit("causal", options.toBuilder().interactionConstraints(List.of(List.of("x1", "treatment"), List.of("x2", "g")))
                .build(), WrapperOptions.defaults(), RunOptions.threads(1))) {
            assertNotEquals(Arrays.toString(reference), Arrays.toString(model.toBytes()));
        }
        // binary response with its level, and the hurdle model without the log
        double[] binary = Arrays.stream(numbers("y", 0, n)).map(v -> v > 1 ? 1 : 0).toArray();
        try (WrapperModel model = Bart.bartMachineCausal(table(0, n), numbers("treatment", 0, n), binary, options,
                WrapperOptions.builder().binary(true).eventLevel("high").build(), RunOptions.threads(1))) {
            assertEquals("high", model.eventLevel());
        }
        try (WrapperModel plain = fit("hurdle", options, WrapperOptions.defaults(), RunOptions.threads(1));
                WrapperModel model = fit("hurdle", options, WrapperOptions.builder().logTransform(false).build(), RunOptions.threads(1))) {
            assertFalse(Arrays.equals(plain.toBytes(), model.toBytes()));
            Results draws = model.predictHurdle(table(0, 10), 0.9, 3, true, 1);
            assertArrayEquals(new long[] {10, 100}, draws.array("predictive_draws").dims());
            assertArrayEquals(draws.get("predictive_draws"), model.predictHurdle(table(0, 10), 0.9, 3, true, 4).get("predictive_draws"));
        }
        try (WrapperModel model = fit("survival", options, WrapperOptions.builder().numTimePoints(5).build(), RunOptions.threads(1))) {
            assertEquals(5, model.summaryValues().get("times").length);
        }
    }
}
