package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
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
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

/** Multiclass models against bindings/reference/multiclass: the same bytes and every number, exactly. */
class MulticlassTest {
    static final Path DIRECTORY = Reference.DIRECTORY.resolve("multiclass");
    static Map<String, List<String>> data;
    static List<String> levels;
    static BartOptions options;

    @BeforeAll
    static void read() throws IOException {
        data = WrapperTest.csvOf(DIRECTORY.resolve("data.csv"));
        levels = data.get("g").stream().distinct().sorted().toList();
        BartOptions.Builder o = BartOptions.builder();
        for (String line : Files.readAllLines(DIRECTORY.resolve("options.txt"))) {
            if (!line.contains("=")) {
                continue; // the notes on the classes, which the tests below set
            }
            String[] setting = line.split("=");
            int value = Integer.parseInt(setting[1]);
            switch (setting[0]) {
                case "num_trees" -> o.numTrees(value);
                case "num_burn_in" -> o.numBurnIn(value);
                case "num_samples" -> o.numSamples(value);
                case "num_chains" -> o.numChains(value);
                case "seed" -> o.seed(value);
                case "sparse" -> o.sparse(value != 0);
                case "sample_k" -> o.sampleK(value < 0 ? null : value != 0);
                default -> throw new AssertionError("unknown option " + line);
            }
        }
        options = o.build();
    }

    static int rows() {
        return data.get("y").size();
    }

    static DataTable table(int from, int to) {
        return DataTable.builder()
                .numbers("x1", data.get("x1").subList(from, to).stream().mapToDouble(Double::parseDouble).toArray())
                .numbers("x2", data.get("x2").subList(from, to).stream().mapToDouble(Double::parseDouble).toArray())
                .factor("g", data.get("g").subList(from, to), levels).build();
    }

    static String[] y() {
        return data.get("y").toArray(String[]::new);
    }

    static MulticlassOptions optionsOf(String method) {
        return switch (method) {
            case "sequential" -> MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.SEQUENTIAL).classOrder(List.of("lo", "mid", "hi")).build();
            case "probit" -> MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.PROBIT).referenceClass("lo").build();
            default -> MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.PROBIT_INDEPENDENT).build();
        };
    }

    static Map<String, double[]> expected(String method) throws IOException {
        Map<String, double[]> out = new LinkedHashMap<>();
        for (String line : Files.readAllLines(DIRECTORY.resolve(method + "_predictions.txt"))) {
            String[] fields = line.split(" ");
            out.put(fields[0], Arrays.stream(fields, 1, fields.length).mapToDouble(Double::parseDouble).toArray());
        }
        return out;
    }

    @ParameterizedTest
    @CsvSource({"sequential,1", "sequential,4", "probit_independent,1", "probit_independent,4", "probit,1", "probit,4"})
    void aFitIsTheReference(String method, int numThreads) throws IOException {
        AtomicInteger calls = new AtomicInteger();
        try (MulticlassModel model = Bart.bartMachineMulticlass(table(0, rows()), Response.classes(y()), options, optionsOf(method),
                RunOptions.threads(numThreads).withProgress(share -> calls.incrementAndGet() > 0))) {
            assertTrue(calls.get() > 0);
            assertArrayEquals(Files.readAllBytes(DIRECTORY.resolve(method + ".bart")), model.toBytes());
            Map<String, double[]> expected = expected(method);
            assertEquals(ReferenceTest.masked(Files.readString(DIRECTORY.resolve("summary_" + method + "_fit.txt"))),
                    ReferenceTest.masked(model.summary()));
            Results fit = model.fitResults();
            for (String name : List.of("p_hat_train", "counts", "misclassified", "brier", "log_loss")) {
                assertArrayEquals(expected.get("fit." + name), fit.get(name), name);
            }
            Results errors = MulticlassModel.errors(y(), fit.matrix("p_hat_train"), model.classLabels());
            assertArrayEquals(expected.get("fit.brier"), errors.get("brier"));
            assertArrayEquals(expected.get("fit.counts"), errors.get("counts"));
            MulticlassTestPredictions test = model.bartPredictForTestData(table(0, rows()), y(), RunOptions.threads(numThreads));
            assertArrayEquals(expected.get("fit.counts"), test.errors().get("counts"));
            assertArrayEquals(expected.get("fit.misclassified"), test.errors().get("misclassified"));
            assertEquals(expected.get("fit.brier")[0], test.errors().scalar("brier"), 1e-12);
            assertArrayEquals(expected.get("fit.p_hat_train"), test.pHat().toArray(), 1e-12);
            assertArrayEquals(model.predictClass(table(0, rows()), numThreads), test.yHat());
            String[] other = y();
            other[3] = "zebra";
            assertTrue(assertThrows(IllegalArgumentException.class, () -> model.bartPredictForTestData(table(0, rows()), other)).getMessage()
                    .contains("new_y has levels the model was not trained on: zebra"));
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"sequential", "probit_independent", "probit"})
    void theFileOfTheReferenceGivesEveryNumber(String method) throws IOException {
        Path file = DIRECTORY.resolve(method + ".bart");
        assertEquals("multiclass_" + method, Bart.kindOf(Files.readAllBytes(file)).label());
        try (SavedModel saved = Bart.bartMachineLoad(file)) {
            MulticlassModel model = assertInstanceOf(MulticlassModel.class, saved);
            assertEquals(method, model.method().name().toLowerCase(java.util.Locale.ROOT));
            assertEquals(List.of("hi", "lo", "mid"), model.classLabels());
            Map<String, double[]> expected = expected(method);
            DataTable first = table(0, 10);
            for (int threads : new int[] {1, 4}) {
                assertArrayEquals(expected.get("probabilities.mean"), model.predict(first, threads).toArray());
                List<Double> draws = new ArrayList<>();
                for (Matrix m : model.bartMachineGetPosterior(first, threads).values()) {
                    Arrays.stream(m.toArray()).forEach(draws::add);
                }
                assertArrayEquals(expected.get("probabilities.draws"), draws.stream().mapToDouble(Double::doubleValue).toArray());
                List<Double> ends = new ArrayList<>();
                for (Intervals i : model.calcCredibleIntervals(first, 0.95, threads).values()) {
                    Arrays.stream(i.lower()).forEach(ends::add);
                    Arrays.stream(i.upper()).forEach(ends::add);
                }
                assertArrayEquals(expected.get("credible_intervals"), ends.stream().mapToDouble(Double::doubleValue).toArray());
            }
            assertEquals(Files.readString(DIRECTORY.resolve("summary_" + method + "_loaded.txt")), model.summary());
            assertTrue(model.fitResults().names().isEmpty());
            assertEquals(100, model.numDraws());
            assertEquals(10, model.numTrees());
            assertEquals(List.of("x1", "x2", "g"), model.trainingColumns().stream().map(TrainingColumn::name).toList());
            assertEquals(List.of("x1", "x2", "g_a", "g_b", "g_c"), model.featureNames());
            if (method.equals("sequential")) {
                assertEquals(List.of("lo", "mid", "hi"), model.classOrder());
            }
            if (method.equals("probit")) {
                assertEquals("lo", model.referenceClass());
                List<Matrix> covariances = model.covariances();
                assertEquals(100, covariances.size());
                assertEquals(2, covariances.get(0).rows());
            } else {
                assertNull(model.referenceClass());
                assertThrows(IllegalStateException.class, model::covariances);
            }
            assertEquals(10, model.predictClass(first, 1).length);
            assertTrue(model.toString().contains(method));
        }
    }

    @Test
    void plainFitsOfMoreClassesAreMulticlass() throws IOException {
        assertEquals(MulticlassOptions.Method.PROBIT_INDEPENDENT, MulticlassOptions.defaults().multiclassMethod());
        try (SavedModel model = Bart.bartMachineClasses(table(0, rows()), Response.classes(y()), options, RunOptions.threads(1))) {
            assertInstanceOf(MulticlassModel.class, model);
            assertArrayEquals(Files.readAllBytes(DIRECTORY.resolve("probit_independent.bart")), model.toBytes());
        }
        assertEquals(List.of("hi", "lo", "mid"), Response.classes(y()).classes());
        assertTrue(assertThrows(IllegalArgumentException.class, () -> Bart.bartMachine(table(0, rows()), Response.classes(y()), options,
                RunOptions.threads(1))).getMessage().contains("Bart.bartMachineMulticlass()"));
    }

    @Test
    void refusals() throws IOException {
        int n = rows();
        String[] two = Arrays.stream(y()).map(v -> v.equals("hi") ? "a" : "b").toArray(String[]::new);
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineMulticlass(table(0, n), Response.classes(two), options,
                MulticlassOptions.defaults(), RunOptions.threads(1)));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineMulticlass(table(0, 10), Response.classes(y()), options,
                MulticlassOptions.defaults(), RunOptions.threads(1)));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineMulticlass(table(0, n), Response.classes(y()), options,
                MulticlassOptions.builder().referenceClass("none").build(), RunOptions.threads(1)));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineMulticlass(table(0, n), Response.classes(y()), options.toBuilder().numTrees(0)
                .build(), MulticlassOptions.defaults(), RunOptions.threads(1)));
        assertThrows(BartInterruptedException.class, () -> Bart.bartMachineMulticlass(table(0, n), Response.classes(y()), options,
                MulticlassOptions.defaults(), RunOptions.threads(1).withProgress(share -> false)));
        assertThrows(IllegalArgumentException.class, () -> Response.classes(y(), "hi"));
        byte[] regression = Files.readAllBytes(Reference.DIRECTORY.resolve("regression/model.bart"));
        assertThrows(IllegalArgumentException.class, () -> MulticlassModel.fromBytes(regression));
        assertThrows(IllegalArgumentException.class, () -> BartModel.fromBytes(Files.readAllBytes(DIRECTORY.resolve("probit.bart"))));
        MulticlassModel model = (MulticlassModel) Bart.bartMachineLoad(DIRECTORY.resolve("sequential.bart"));
        model.close();
        assertThrows(IllegalStateException.class, () -> model.predict(table(0, 10), 1));
        assertThrows(IllegalStateException.class, model::summary);
    }
}
