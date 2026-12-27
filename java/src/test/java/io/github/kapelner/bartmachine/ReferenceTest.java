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
import java.security.MessageDigest;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

/** The same numbers, to the last bit, as every other language has. */
class ReferenceTest {
    private static final Pattern BUILD_TIME = Pattern.compile("built in [0-9.]+ (secs|mins)");

    static String masked(String text) {
        return BUILD_TIME.matcher(text).replaceAll("built in TIME");
    }

    private static void checkSummary(Reference r, String file, String actual) throws IOException {
        assertEquals(masked(Files.readString(r.directory.resolve(file))), masked(actual), file);
    }

    private static void check(Reference r, BartModel model, int numThreads) throws IOException {
        assertArrayEquals(r.column("predictions.csv", "mean"), model.predict(r.data, numThreads));
        Intervals credible = model.calcCredibleIntervals(r.data, 0.95, numThreads);
        assertArrayEquals(r.column("predictions.csv", "credible_lower"), credible.lower());
        assertArrayEquals(r.column("predictions.csv", "credible_upper"), credible.upper());
        assertArrayEquals(r.column("posterior_row1.csv", "draw"), model.bartMachineGetPosterior(r.data, numThreads).row(0));
        assertEquals(r.response.isClassification(), model.isClassification());
        if (!model.isClassification()) {
            Intervals future = model.calcPredictionIntervals(r.data, 0.95, 0, numThreads);
            assertArrayEquals(r.column("predictions.csv", "prediction_lower"), future.lower());
            assertArrayEquals(r.column("predictions.csv", "prediction_upper"), future.upper());
            assertArrayEquals(r.column("sigsqs.csv", "sigsq"), model.getSigsqs());
        }
        List<String> features = r.header("split_counts.csv");
        assertEquals(features, model.featureNames());
        Map<String, List<String>> expected = r.csv("split_counts.csv");
        int[][] counts = model.getVarCountsOverChain();
        assertEquals(100, counts.length);
        for (int g = 0; g < counts.length; g++) {
            for (int j = 0; j < features.size(); j++) {
                assertEquals(Integer.parseInt(expected.get(features.get(j)).get(g)), counts[g][j]);
            }
        }
    }

    @ParameterizedTest
    @CsvSource({"regression,1", "regression,4", "classification,1", "classification,4"})
    void aFitIsTheReference(String name, int numThreads, @TempDir Path directory) throws Exception {
        Reference r = new Reference(name);
        try (BartModel model = r.fit(numThreads)) {
            check(r, model, numThreads);
            byte[] expected = Files.readAllBytes(r.directory.resolve("model.bart"));
            assertArrayEquals(expected, model.toBytes());
            String sum = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(model.toBytes()));
            assertTrue(Files.readString(Reference.DIRECTORY.resolve("SHA256SUMS")).contains(sum + "  " + name + "/model.bart"));
            Path file = directory.resolve("mod\u00e8le.bart");
            model.bartMachineSave(file);
            assertArrayEquals(expected, Files.readAllBytes(file));
            byte[] version1 = Files.readAllBytes(r.directory.resolve("model_v1.bart"));
            assertArrayEquals(version1, model.toBytes(1));
            assertArrayEquals(Files.readAllBytes(r.directory.resolve(model.isClassification() ? "model_v2.bart" : "model.bart")), model.toBytes(2));
            assertArrayEquals(expected, model.toBytes(0));
            model.bartMachineSave(file, 1);
            assertArrayEquals(version1, Files.readAllBytes(file));
            assertThrows(IllegalArgumentException.class, () -> model.toBytes(model.isClassification() ? 4 : 3));
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theSummaryIsRs(String name) throws IOException {
        Reference r = new Reference(name);
        ClassLabels labels = new ClassLabels("0", "1");
        try (BartModel model = r.fit(1)) {
            assertEquals(r.data.rows(), model.numRows());
            checkSummary(r, "summary_fit.txt", model.summary(labels, 0.5));
            checkSummary(r, "summary_fit.txt", model.summary());
            if (model.isClassification()) {
                checkSummary(r, "summary_fit_prob_rule_0.7.txt", model.summary(labels, 0.7));
            }
            assertTrue(model.toString().startsWith("BartModel["));
        }
        try (BartModel model = (BartModel) Bart.bartMachineLoad(r.directory.resolve("model.bart"))) {
            assertEquals(0, model.numRows());
            checkSummary(r, "summary_loaded.txt", model.summary(labels, 0.5));
            checkSummary(r, "summary_loaded.txt", model.summary());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theFileOfVersion1GivesTheSame(String name) throws IOException {
        Reference r = new Reference(name);
        Path file = r.directory.resolve("model_v1.bart");
        assertEquals(name, Bart.kindOf(Files.readAllBytes(file)).label());
        try (SavedModel saved = Bart.bartMachineLoad(file)) {
            BartModel model = assertInstanceOf(BartModel.class, saved);
            assertEquals(name.equals("regression") ? ModelKind.REGRESSION : ModelKind.CLASSIFICATION, model.kind());
            check(r, model, 1);
            check(r, model, 4);
            byte[] expected = Files.readAllBytes(r.directory.resolve("model.bart"));
            if (model.isClassification()) { // without names, as model_v2.bart; with those the user gives it is model.bart
                assertNull(model.classLabels());
                assertArrayEquals(Files.readAllBytes(r.directory.resolve("model_v2.bart")), model.toBytes());
                try (BartModel old = (BartModel) Bart.bartMachineLoad(r.directory.resolve("model_v2.bart"));
                        BartModel named = old.withClassLabels(new ClassLabels("0", "1"))) {
                    check(r, old, 1);
                    assertArrayEquals(expected, named.toBytes());
                }
            } else {
                assertArrayEquals(expected, model.toBytes());
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theFileOfTheReferenceGivesTheSame(String name) throws IOException {
        Reference r = new Reference(name);
        try (BartModel model = (BartModel) Bart.bartMachineLoad(r.directory.resolve("model.bart"))) {
            check(r, model, 1);
            check(r, model, 4);
            assertEquals(List.of(new TrainingColumn("x1", List.of()), new TrainingColumn("x2", List.of()),
                    new TrainingColumn("group", List.of("blue", "green", "red"))), model.trainingColumns());
        }
    }
}
