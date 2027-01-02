package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.IntStream;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

/** summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R). */
class PosteriorSummaryTest {
    private static final String NO = "is for regression: the predictions of this model are the posterior means of class probabilities";
    private static final RunOptions VERBOSE = RunOptions.threads(2).withVerbose(true);
    private static Map<String, double[]> want;
    private static List<String> warnings;
    private static double[] y;
    private static double[] time;

    @BeforeAll
    static void read() throws IOException {
        Path folder = Reference.DIRECTORY.resolve("posterior_summary");
        want = NodesTest.numbersOf(folder.resolve("numbers.txt"));
        warnings = Files.readAllLines(folder.resolve("warnings.txt"));
        Map<String, List<String>> columns = WrapperTest.csvOf(Reference.DIRECTORY.resolve("wrappers/data.csv"));
        y = Reference.numbers(columns.get("y"));
        time = Reference.numbers(columns.get("time"));
    }

    private static double[] reversed(double[] v) {
        return IntStream.range(0, v.length).mapToDouble(i -> v[v.length - 1 - i]).toArray();
    }

    private static SavedModel load(String file) throws IOException {
        return Bart.fromBytes(Files.readAllBytes(Reference.DIRECTORY.resolve(file)));
    }

    private static String name(SummarizePosteriorVia via) {
        return via.name().toLowerCase(java.util.Locale.ROOT);
    }

    @Test
    void aPlainModel() throws IOException {
        Reference r = new Reference("regression");
        double[] response = r.numbersOf("y");
        try (BartModel m = assertInstanceOf(BartModel.class, load("regression/model.bart"))) {
            for (SummarizePosteriorVia via : SummarizePosteriorVia.values()) {
                assertArrayEquals(want.get("regression." + name(via)), m.predict(r.data, via, VERBOSE));
                TestPredictions test = m.bartPredictForTestData(r.data, reversed(response), via, VERBOSE);
                assertArrayEquals(want.get("regression." + name(via)), test.yHat());
                String of = "test." + name(via) + ".";
                assertEquals(want.get(of + "L1_err")[0], test.regressionErrors().l1());
                assertEquals(want.get(of + "L2_err")[0], test.regressionErrors().l2());
                assertEquals(want.get(of + "rmse")[0], test.regressionErrors().rmse());
            }
        }
    }

    @Test
    void modelsWithAdditions() throws IOException {
        Map<String, String> files = Map.of("upper", "quantile/upper.bart", "heteroskedastic", "extended/heteroskedastic.bart", "of_log", "extended/of_log.bart",
                "unreliable", "posterior_summary/unreliable.bart");
        for (String model : files.keySet()) {
            try (ExtendedModel m = assertInstanceOf(ExtendedModel.class, load(files.get(model)))) {
                for (SummarizePosteriorVia via : SummarizePosteriorVia.values()) {
                    Results[] r = new Results[1];
                    String said = StudiesTest.printed(() -> r[0] = m.predict(ExtendedTest.all(), 0.95, false, via, VERBOSE))[1];
                    boolean bad = model.equals("unreliable") && via == SummarizePosteriorVia.MEAN;
                    assertEquals(bad ? "Warning: " + warnings.get(0) + "\n" : "", said);
                    assertArrayEquals(want.get(model + "." + name(via)), r[0].get("y_hat"));
                    assertArrayEquals(want.get(model + ".mean"), r[0].get("mean"));
                    if (bad) {
                        assertArrayEquals(want.get("unreliable_means"), r[0].get("unreliable_means"));
                    }
                    if (model.equals("upper")) {
                        QuantileErrors e = m.bartPredictForTestData(ExtendedTest.all(), reversed(y), via, VERBOSE).errors();
                        String of = "test_upper." + name(via) + ".";
                        assertEquals(new QuantileErrors(want.get(of + "check_loss")[0], want.get(of + "PseudoR1")[0], want.get(of + "share_below")[0]), e);
                    }
                }
                if (model.equals("of_log") || model.equals("unreliable")) { // the held-out RMSE is that of the means
                    boolean bad = model.equals("unreliable");
                    String warning = bad ? "Warning: " + warnings.get(0) + "\n" : "";
                    HeldOutData test = HeldOutData.of(ExtendedTest.all(), time);
                    SummaryValues[] s = new SummaryValues[1];
                    assertEquals(warning, StudiesTest.printed(() -> s[0] = m.summaryValues(test, VERBOSE))[1]);
                    assertEquals(bad ? want.get("unreliable_means")[0] : 0, s[0].values().scalar("unreliable_means"));
                    assertEquals(warning, StudiesTest.printed(() -> m.summary(test, VERBOSE))[1]);
                    assertEquals("", StudiesTest.printed(() -> m.summary(test))[1]);
                }
            }
        }
        try (ExtendedModel ordinal = assertInstanceOf(ExtendedModel.class, load("extended/ordinal.bart"))) {
            String message = assertThrows(IllegalArgumentException.class,
                    () -> ordinal.predict(ExtendedTest.all(), 0.95, false, SummarizePosteriorVia.MODE, VERBOSE)).getMessage();
            assertTrue(message.contains(NO), message);
        }
    }

    @Test
    void crossValidation() {
        int[] folds = IntStream.range(0, y.length).map(i -> i % 3).toArray();
        BartOptions.Builder plain = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7);
        BartOptions options = plain.build();
        BartOptions ofLog = plain.responseTransform(BartOptions.ResponseTransform.LOG).build();
        ExtendedOptions noise = ExtendedOptions.builder().heteroskedastic(true).numVarianceTrees(5).build();
        ExtendedOptions wild = ExtendedOptions.builder().heteroskedastic(true).numVarianceTrees(5).variancePriorSd(10).build();
        record Case(double[] response, BartOptions options, ExtendedOptions parts) { }
        Map<String, Case> cases = new LinkedHashMap<>();
        cases.put("cv", new Case(y, options, null));
        cases.put("cv_hetero", new Case(y, options, noise));
        cases.put("cv_log", new Case(time, ofLog, null));
        cases.put("cv_unreliable", new Case(time, ofLog, wild));
        Grid none = Grid.builder().build();
        cases.forEach((name, c) -> {
            for (SummarizePosteriorVia via : SummarizePosteriorVia.values()) {
                CrossValidation[] cv = new CrossValidation[1];
                String said = StudiesTest.printed(() -> cv[0] = Bart.kFoldCv(ExtendedTest.all(), Response.numeric(c.response()), c.options(), c.parts(), none, folds,
                        CvOptions.Loss.BRIER, 0.5, via, VERBOSE))[1];
                assertEquals(name.equals("cv_unreliable") && via == SummarizePosteriorVia.MEAN ? "Warning: " + warnings.get(1) + "\n" : "", said);
                String of = name + "." + name(via) + ".";
                assertArrayEquals(want.get(of + "y_hat"), cv[0].predictions().toArray());
                assertArrayEquals(want.get(of + "L1_err"), cv[0].l1Err());
                assertArrayEquals(want.get(of + "L2_err"), cv[0].l2Err());
                assertArrayEquals(want.get(of + "rmse"), cv[0].rmse());
                assertArrayEquals(want.get(of + "PseudoRsq"), cv[0].pseudoRsq());
            }
        });
        String[] labels = IntStream.range(0, y.length).mapToObj(i -> i % 2 == 0 ? "a" : "b").toArray(String[]::new);
        String message = assertThrows(IllegalArgumentException.class, () -> Bart.kFoldCv(ExtendedTest.all(), Response.classes(labels), options, null, none, 3,
                CvOptions.Loss.BRIER, 0.5, SummarizePosteriorVia.MEDIAN, VERBOSE)).getMessage();
        assertTrue(message.contains(NO), message);
    }
}
