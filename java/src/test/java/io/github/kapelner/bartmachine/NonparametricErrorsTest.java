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
import java.util.List;
import java.util.Map;
import java.util.stream.IntStream;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/** Models with nonparametric errors against bindings/reference/dpm (make_dpm_reference.R): the same files, numbers and texts. */
class NonparametricErrorsTest {
    private static final Path FOLDER = Reference.DIRECTORY.resolve("dpm");
    private static final RunOptions TWO = RunOptions.threads(2);
    private static final BartOptions OPTIONS = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7).nonparametricErrors(true).build();
    private static final ExtendedOptions NONE = ExtendedOptions.builder().build();
    private static Map<String, List<String>> columns;
    private static double[] y;

    @BeforeAll
    static void read() throws IOException {
        columns = WrapperTest.csvOf(Reference.DIRECTORY.resolve("wrappers/data.csv"));
        y = Reference.numbers(columns.get("y"));
    }

    /** The first rows; x2 is missing in every seventh row, if asked for. */
    private static DataTable table(int rows, boolean missing) {
        double[] x1 = Reference.numbers(columns.get("x1")), x2 = Reference.numbers(columns.get("x2"));
        return DataTable.builder().numbers("x1", Arrays.copyOf(x1, rows))
                .numbers("x2", IntStream.range(0, rows).mapToDouble(i -> missing && i % 7 == 2 ? Double.NaN : x2[i]).toArray())
                .factor("g", columns.get("g").subList(0, rows)).build();
    }

    private static ExtendedModel fit(String name, RunOptions run) {
        BartOptions.Builder o = OPTIONS.toBuilder();
        ExtendedOptions.Builder e = ExtendedOptions.builder();
        switch (name) {
            case "linear" -> {
                e.linearCovariates("x2");
                o.errorPrior(ErrorPrior.defaults().withNu(5).withQ(0.9).withMeanScale(5).withConcentration(0.7));
            }
            case "missing" -> o.useMissingData(true).errorPrior(ErrorPrior.defaults().withMaxClusters(20).withPower(0));
            case "mean" -> o.varianceEstimate(BartOptions.VarianceEstimate.VARIANCE);
            default -> { }
        }
        return Bart.bartMachineExtended(table(y.length, name.equals("missing")), Response.numeric(y), o.build(), e.build(), run);
    }

    private static void sameText(String name, String text) throws IOException {
        assertEquals(String.join("\n", StudiesTest.textOf(FOLDER.resolve("messages.txt"), name)).stripTrailing(),
                text.replaceAll("built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,").stripTrailing(), name);
    }

    private static double[] backwards() {
        return IntStream.range(0, y.length).mapToDouble(i -> y[y.length - 1 - i]).toArray();
    }

    @ParameterizedTest
    @ValueSource(strings = {"plain", "linear", "missing", "mean"})
    void theModelsAreRs(String name) throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        byte[] file = Files.readAllBytes(FOLDER.resolve(name + ".bart"));
        try (ExtendedModel one = fit(name, RunOptions.threads(1))) {
            assertArrayEquals(file, one.toBytes());
        }
        DataTable all = table(y.length, name.equals("missing")), rows = table(9, name.equals("missing"));
        HeldOutData test = HeldOutData.of(all, backwards());
        try (ExtendedModel fitted = fit(name, TWO); ExtendedModel loaded = assertInstanceOf(ExtendedModel.class, Bart.fromBytes(file))) {
            for (ExtendedModel m : List.of(fitted, loaded)) {
                assertArrayEquals(file, m.toBytes());
                assertEquals(ModelKind.NONPARAMETRIC_ERRORS, m.kind());
                assertTrue(m.hasNonparametricErrors() && !m.isHeteroskedastic());
                Results got = m.predict(rows, 0.95, true, TWO);
                for (String key : List.of("mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper")) {
                    assertArrayEquals(want.get(key), got.get(key), key);
                }
                Results narrow = m.predict(rows, 0.8, false, TWO);
                assertArrayEquals(want.get("prediction_80_lower"), narrow.get("prediction_lower"));
                assertArrayEquals(want.get("prediction_80_upper"), narrow.get("prediction_upper"));
                Results density = m.getErrorDensity();
                assertEquals(List.of("grid", "density", "intervals", "density_posterior_samples", "num_clusters", "concentration"), List.copyOf(density.names()));
                assertEquals(201, density.matrix("density_posterior_samples").rows());
                for (String key : List.of("grid", "density", "intervals", "num_clusters", "concentration")) {
                    assertArrayEquals(want.get("density." + key), density.get(key), key);
                }
                Results at = m.getErrorDensity(new double[] {-1, -0.5, 0, 0.5, 1}, 0.8, RunOptions.threads(1));
                for (String key : List.of("density", "intervals", "density_posterior_samples")) {
                    assertArrayEquals(want.get("density_at." + key), at.get(key), key);
                }
                if (want.containsKey("beta")) {
                    assertArrayEquals(want.get("beta"), m.getLinearPart().get("beta"));
                }
                try (BartModel trees = m.trees()) {
                    assertArrayEquals(want.get("sigsqs"), trees.getSigsqs());
                }
                sameText(name + (m == fitted ? ".fit" : ".loaded"), m.summary());
            }
            if (name.equals("plain")) {
                sameText("plain.held_out", fitted.summary(test));
            }
            sameText(name + ".convergence", fitted.bartMachineConvergenceDiagnostics(all).text());
            assertMessage("does not assume normal errors", fitted::checkAssumptionErrorNormality);
        }
    }

    private static void assertMessage(String words, Executable call) {
        String message = assertThrows(IllegalArgumentException.class, call).getMessage();
        assertTrue(message.contains(words), message);
    }

    @Test
    void theOptions() {
        assertFalse(BartOptions.defaults().nonparametricErrors());
        assertEquals(ErrorPrior.defaults(), BartOptions.defaults().errorPrior());
        ErrorPrior prior = new ErrorPrior(3.0, 0.9, 5.0, 20, 1.0, 0.5);
        assertEquals(prior, OPTIONS.toBuilder().errorPrior(prior).build().errorPrior());
        assertTrue(OPTIONS.nonparametricErrors());
    }

    @Test
    void whatIsRefused() throws IOException {
        DataTable data = table(y.length, false);
        Response numeric = Response.numeric(y);
        assertMessage("heteroskedastic", () -> Bart.bartMachineExtended(data, numeric, OPTIONS, ExtendedOptions.builder().heteroskedastic(true).build(), TWO));
        assertMessage("random_intercepts", () -> Bart.bartMachineExtended(data, numeric, OPTIONS, ExtendedOptions.builder().randomIntercepts("g").build(), TWO));
        assertMessage("censored", () -> Bart.bartMachineExtended(data, numeric, OPTIONS, ExtendedOptions.builder().yUpper(y).build(), TWO));
        assertMessage("num_warm_start", () -> Bart.bartMachineExtended(data, numeric, OPTIONS.toBuilder().numWarmStart(2).build(), NONE, TWO));
        assertMessage("response_transform", () -> Bart.bartMachineExtended(data, Response.numeric(Arrays.stream(y).map(Math::exp).toArray()),
                OPTIONS.toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build(), NONE, TWO));
        assertMessage("numeric response", () -> Bart.bartMachineExtended(data, Response.classes(columns.get("event").toArray(String[]::new)), OPTIONS, NONE, TWO));
        assertMessage("above 2", () -> Bart.bartMachineExtended(data, numeric, OPTIONS.toBuilder().errorPrior(ErrorPrior.defaults().withNu(2)).build(), NONE, TWO));
        assertMessage("finite", () -> OPTIONS.toBuilder().errorPrior(ErrorPrior.defaults().withQ(Double.NaN)));
        BartOptions priorOnly = OPTIONS.toBuilder().nonparametricErrors(false).errorPrior(ErrorPrior.defaults().withNu(5)).build();
        assertMessage("only used with", () -> Bart.bartMachine(data, numeric, priorOnly, TWO));
        assertMessage("nonparametric_errors", () -> Bart.bartMachine(data, numeric, OPTIONS, TWO));
        assertMessage("nonparametric_errors", () -> Bart.kFoldCv(data, numeric, OPTIONS, Grid.builder().build(), IntStream.range(0, y.length).map(i -> i % 3).toArray(), TWO));
        try (ExtendedModel other = (ExtendedModel) Bart.fromBytes(Files.readAllBytes(Reference.DIRECTORY.resolve("extended/heteroskedastic.bart")));
                ExtendedModel model = (ExtendedModel) Bart.fromBytes(Files.readAllBytes(FOLDER.resolve("plain.bart")))) {
            assertFalse(other.hasNonparametricErrors());
            assertMessage("not built with nonparametric_errors", other::getErrorDensity);
            assertMessage("grid", () -> model.getErrorDensity(new double[0], 0.95, TWO));
            assertMessage("conf_level", () -> model.getErrorDensity(null, 1, TWO));
        }
    }
}
