package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.stream.IntStream;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/** The models of a quantile against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same files, numbers and texts, fitted and loaded. */
class QuantileTest {
    private static final Path FOLDER = Reference.DIRECTORY.resolve("quantile");
    private static final RunOptions TWO = RunOptions.threads(2);
    private static final ExtendedOptions NONE = ExtendedOptions.builder().build();
    private static Map<String, List<String>> columns;
    private static double[] y;

    @BeforeAll
    static void read() throws IOException {
        columns = WrapperTest.csvOf(Reference.DIRECTORY.resolve("wrappers/data.csv"));
        y = Reference.numbers(columns.get("y"));
    }

    private static BartOptions.Builder options() {
        return BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7);
    }

    private static double[] reversed(double[] v) {
        return IntStream.range(0, v.length).mapToDouble(i -> v[v.length - 1 - i]).toArray();
    }

    private static void assertMessage(String part, Runnable action) {
        String message = assertThrows(IllegalArgumentException.class, action::run).getMessage();
        assertTrue(message.contains(part), message);
    }

    @ParameterizedTest
    @ValueSource(strings = {"upper", "upper_k2", "mixed"})
    void theModelsAreRs(String name) throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        byte[] file = Files.readAllBytes(FOLDER.resolve(name + ".bart"));
        boolean mixed = name.equals("mixed");
        double quantile = mixed ? 0.3 : 0.8;
        BartOptions options = (name.equals("upper_k2") ? options().k(2) : options()).quantile(quantile).build();
        ExtendedOptions parts = mixed ? ExtendedOptions.builder().linearCovariates("x2").randomIntercepts("g").build() : NONE;
        Response response = Response.numeric(y);
        DataTable all = ExtendedTest.all();
        int[] rows = {0, 1, 2, 3, 4, 5, 6, 7, 8, 0};
        List<String> groups = new ArrayList<>(Arrays.stream(rows).mapToObj(columns.get("g")::get).toList());
        if (mixed) {
            groups.set(9, "d"); // a group that the training data did not have
        }
        DataTable at = DataTable.builder().numbers("x1", Arrays.stream(rows).mapToDouble(i -> Reference.numbers(columns.get("x1"))[i]).toArray())
                .numbers("x2", Arrays.stream(rows).mapToDouble(i -> Reference.numbers(columns.get("x2"))[i]).toArray()).factor("g", groups).build();
        try (ExtendedModel one = Bart.bartMachineExtended(all, response, options, parts, RunOptions.threads(1));
                ExtendedModel fitted = Bart.bartMachineExtended(all, response, options, parts, TWO);
                ExtendedModel loaded = assertInstanceOf(ExtendedModel.class, Bart.fromBytes(file))) {
            assertArrayEquals(file, one.toBytes());
            for (ExtendedModel m : List.of(fitted, loaded)) {
                assertArrayEquals(file, m.toBytes());
                assertEquals(ModelKind.QUANTILE, m.kind());
                assertEquals(quantile, m.quantile().getAsDouble());
                Results got = m.predict(at, 0.95, true, TWO);
                assertEquals(List.of("draws", "lower", "mean", "upper", "y_hat"), got.names().stream().sorted().toList());
                got.names().forEach(key -> assertArrayEquals(want.get(key.equals("y_hat") ? "mean" : key), got.get(key), key));
                if (mixed) {
                    Results part = m.getLinearPart();
                    part.names().forEach(key -> assertArrayEquals(want.get(key), part.get(key), key));
                }
                String masked = m.summary().replaceAll("built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,").replaceFirst("\n$", "");
                assertEquals(StudiesTest.textOf(FOLDER.resolve("messages.txt"), name + (m == fitted ? ".fit" : ".loaded")), Arrays.asList(masked.split("\n", -1)));
                QuantileTestPredictions test = m.bartPredictForTestData(all, reversed(y), TWO);
                assertArrayEquals(want.get("test.y_hat"), test.yHat());
                assertArrayEquals(want.get("test.e"), test.e());
                assertEquals(new QuantileErrors(want.get("test.check_loss")[0], want.get("test.PseudoR1")[0], want.get("test.share_below")[0]), test.errors());
                Results values = m.summaryValues().values();
                Glance glance = m.glance();
                List<String> known = new ArrayList<>(List.of("quantile", "prior_k", "sigsq_mean"));
                if (m == fitted) {
                    known.addAll(List.of("check_loss", "PseudoR1", "share_below", "rhat", "sig_sq_est"));
                }
                known.forEach(key -> assertArrayEquals(want.get("summary." + key), values.get(key), key));
                assertFalse(values.has("rmse"));
                assertTrue(Double.isNaN(glance.sigma()) && Double.isNaN(glance.rmse()) && Double.isNaN(glance.rSquared()));
                assertEquals(quantile, glance.quantile());
                assertEquals(m == fitted ? want.get("glance.check_loss")[0] : Double.NaN, glance.checkLoss());
                assertEquals(m == fitted ? want.get("glance.pseudo.r1")[0] : Double.NaN, glance.pseudoR1());
                String no = "does not support quantile models (this one was built with quantile = " + quantile + ")";
                try (BartModel trees = m.trees()) {
                    assertArrayEquals(want.get("sigsqs"), trees.getSigsqs());
                    assertMessage(no, () -> trees.calcPredictionIntervals(all, 0.95));
                }
                assertMessage(no, () -> m.checkAssumptionErrorNormality(false));
                assertMessage(no, () -> m.summary(HeldOutData.of(all, y)));
            }
            assertArrayEquals(want.get("summary.check_loss"), fitted.fitResults().get("check_loss"));
        }
    }

    @Test
    void theCrossValidationGivesTheCheckLoss() throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve("cv.txt"));
        int[] folds = IntStream.range(0, y.length).map(i -> i % 3).toArray();
        for (String name : List.of("upper", "upper_k2")) {
            BartOptions options = (name.equals("upper_k2") ? options().k(2) : options()).quantile(0.8).build();
            CrossValidation cv = Bart.kFoldCv(ExtendedTest.all(), Response.numeric(y), options, Grid.builder().build(), folds, TWO);
            assertArrayEquals(want.get(name + ".y_hat"), cv.predictions().toArray());
            assertEquals(List.of(new QuantileErrors(want.get(name + ".check_loss")[0], want.get(name + ".PseudoR1")[0], want.get(name + ".share_below")[0])),
                    cv.quantileErrors());
            assertArrayEquals(want.get(name + ".check_loss"), cv.oosError());
            assertNull(cv.rmse());
        }
    }

    private static byte[] file(BartOptions options) {
        try (ExtendedModel m = Bart.bartMachineExtended(ExtendedTest.all(), Response.numeric(y), options, NONE, TWO)) {
            return m.toBytes();
        }
    }

    private static byte[] plain(BartOptions options) {
        try (BartModel m = Bart.bartMachine(ExtendedTest.all(), Response.numeric(y), options, TWO)) {
            return m.toBytes();
        }
    }

    @Test
    void theDefaultOfKIsFiveWithAQuantileOnly() {
        assertArrayEquals(file(options().quantile(0.8).k(5).build()), file(options().quantile(0.8).build()));
        assertFalse(Arrays.equals(file(options().quantile(0.8).k(2).build()), file(options().quantile(0.8).build())));
        assertArrayEquals(plain(options().k(2).build()), plain(options().build()));
    }

    private static void refused(String part, BartOptions.Builder options, ExtendedOptions parts) {
        assertMessage(part, () -> Bart.bartMachineExtended(ExtendedTest.all(), Response.numeric(y), options.build(), parts, TWO));
    }

    @Test
    void whatAQuantileModelCannotDoIsRefused() {
        for (double bad : new double[] {0, 1, -0.1, 1.1}) {
            refused("strictly between 0 and 1", options().quantile(bad), NONE);
        }
        assertMessage("strictly between 0 and 1", () -> options().quantile(Double.NaN));
        refused("k must be positive", options().quantile(0.5).k(0), NONE);
        refused("censored", options().quantile(0.5), ExtendedOptions.builder().censored(new boolean[y.length]).build());
        refused("heteroskedastic", options().quantile(0.5), ExtendedOptions.builder().heteroskedastic(true).build());
        refused("exp() of the predictions", options().quantile(0.5).responseTransform(BartOptions.ResponseTransform.LOG), NONE);
        refused("num_warm_start", options().quantile(0.5).numWarmStart(2), NONE);
        BartOptions half = options().quantile(0.5).build();
        DataTable all = ExtendedTest.all();
        Response classes = Response.classes(columns.get("event").toArray(String[]::new));
        assertMessage("must be numeric", () -> Bart.bartMachineExtended(all, classes, half, NONE, TWO));
        assertMessage("bart_machine_extended", () -> Bart.bartMachine(all, Response.numeric(y), half, TWO));
        assertMessage("check loss", () -> Bart.bartMachineCV(all, Response.numeric(y), half, CvOptions.builder().build(), TWO));
        ExtendedOptions linear = ExtendedOptions.builder().linearCovariates("x2").build();
        try (ExtendedModel m = Bart.bartMachineExtended(all, Response.numeric(y), options().build(), linear, TWO)) {
            assertTrue(m.quantile().isEmpty());
            assertTrue(assertThrows(IllegalStateException.class, () -> m.bartPredictForTestData(all, y)).getMessage().contains("for quantile models"));
        }
    }
}
