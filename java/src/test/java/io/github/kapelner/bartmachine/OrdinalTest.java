package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import io.github.kapelner.bartmachine.CvOptions.Loss;
import java.io.IOException;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.IntStream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * What is done with many ordinal models, and their partial dependence, against bindings/reference/ordinal (make_ordinal_reference.R): every number exactly, as
 * cpp_tests/test_ordinal.py checks through the C interface.
 */
class OrdinalTest {
    private static final Path FOLDER = Reference.DIRECTORY.resolve("ordinal");
    private static final RunOptions TWO = RunOptions.threads(2);
    private static final BartOptions OPTIONS = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7).build();
    private static final List<String> LABELS = List.of("low", "mid", "high");

    /** The data of ExtendedTest, which may run later or not at all. */
    private static String[] response() throws IOException {
        double[] y = Reference.numbers(WrapperTest.csvOf(Reference.DIRECTORY.resolve("wrappers/data.csv")).get("y"));
        return Arrays.stream(y).mapToObj(v -> v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high").toArray(String[]::new);
    }

    private static DataTable firstNine() throws IOException {
        Map<String, List<String>> c = WrapperTest.csvOf(Reference.DIRECTORY.resolve("wrappers/data.csv"));
        return DataTable.builder().numbers("x1", Arrays.copyOf(Reference.numbers(c.get("x1")), 9)).numbers("x2", Arrays.copyOf(Reference.numbers(c.get("x2")), 9))
                .factor("g", c.get("g").subList(0, 9)).build();
    }

    private static ExtendedOptions partsOf(String name) {
        return switch (name) {
            case "mixed" -> ExtendedOptions.builder().linearCovariates("x2").randomIntercepts("g").build();
            case "cloglog" -> ExtendedOptions.builder().ordinalLink(ExtendedOptions.OrdinalLink.CLOGLOG).build();
            default -> ExtendedOptions.defaults();
        };
    }

    private static void same(Map<String, double[]> want, String name, double... values) {
        assertTrue(want.containsKey(name), name);
        assertArrayEquals(want.get(name), values, name);
    }

    private static double[] fromOne(int[] folds) {
        return Arrays.stream(folds).mapToDouble(f -> f + 1).toArray();
    }

    @ParameterizedTest
    @ValueSource(strings = {"plain", "mixed", "cloglog"})
    void crossValidationIsRs(String name) throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        for (int threads = 1; threads <= 2; threads++) {
            OrdinalCrossValidation cv = Bart.kFoldCv(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name), Grid.builder().build(), 3, Loss.RPS,
                    RunOptions.threads(threads));
            same(want, "k_fold.phat", cv.probabilities().get(0).toArray());
            same(want, "k_fold.y_hat", cv.predicted().toArray());
            same(want, "k_fold.folds", fromOne(cv.folds()));
            same(want, "k_fold.confusion_matrix", cv.confusionMatrix().get(0).values().toArray());
            same(want, "k_fold.misclassification_error", cv.misclassificationError());
            same(want, "k_fold.ranked_probability_score", cv.rankedProbabilityScore());
            same(want, "k_fold.brier_score", cv.brierScore());
            same(want, "k_fold.log_loss", cv.logLoss());
            assertArrayEquals(cv.rankedProbabilityScore(), cv.oosError());
            assertEquals(0, cv.best());
        }
        OrdinalCrossValidation given = Bart.kFoldCv(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name), Grid.builder().numTrees(5, 10).build(),
                Arrays.stream(want.get("k_fold.folds")).mapToInt(f -> (int) f - 1).toArray(), Loss.LOG, TWO);
        same(want, "k_fold.phat", given.probabilities().get(1).toArray());
        assertArrayEquals(given.logLoss(), given.oosError());
    }

    private static CvOptions.Builder grid(String name) {
        CvOptions.Builder b = CvOptions.builder().numTreesCvs(5, 10).kFolds(3);
        return name.equals("cloglog") ? b : b.kCvs(1, 2);
    }

    @ParameterizedTest
    @ValueSource(strings = {"plain", "mixed", "cloglog"})
    void theSearchForTheSettingsIsRs(String name) throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        Map<String, CvOptions.Builder> cases = new LinkedHashMap<>();
        cases.put("cv", grid(name));
        cases.put("cv_more", grid(name).alphaCvs(0.95, 0.5).numCutsCvs(0, 20).cvChainShare(0.5).lossFunction(Loss.LOG));
        CvOptions.Builder flags = grid(name).sparseCvs(true, false);
        cases.put("cv_flags", name.equals("cloglog") ? flags : flags.sampleKCvs(false, true));
        for (CvOptions.Search search : List.of(CvOptions.Search.RANDOM, CvOptions.Search.HALVING, CvOptions.Search.BAYESOPT)) {
            cases.put(search.name().toLowerCase(java.util.Locale.ROOT), grid(name).search(search).searchBudget(4));
        }
        for (Map.Entry<String, CvOptions.Builder> c : cases.entrySet()) {
            try (CvFit<ExtendedModel> fit = Bart.bartMachineCV(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name), c.getValue().build(), TWO)) {
                assertEquals(ModelKind.ORDINAL, fit.model().kind());
                same(want, c.getKey() + ".prediction", fit.model().predict(firstNine(), 0.95, false, TWO).get("class_probs"));
                same(want, c.getKey() + ".folds", fromOne(fit.folds()));
                for (String column : List.of("k", "num_trees", "alpha", "oos_error", "percent_diff")) {
                    same(want, c.getKey() + "." + column, fit.cvStats().get(column));
                    if (fit.cvTrials() != null && !column.equals("percent_diff")) {
                        same(want, c.getKey() + ".trial_" + column, fit.cvTrials().get(column));
                    }
                }
                assertEquals(c.getKey().startsWith("cv"), fit.cvTrials() == null);
            }
        }
        for (String what : List.of("cv", "cv_random", "cv_flags")) {
            CvOptions options = !what.equals("cv_random") ? cases.get(what).build()
                    : grid(name).alphaCvs(0.95, 0.5).numCutsCvs(0, 20).search(CvOptions.Search.RANDOM).searchBudget(3).build();
            DataTable data = ExtendedTest.all();
            String[] y = response();
            String said = StudiesTest.printed(() -> Bart.bartMachineCV(data, y, LABELS, OPTIONS, partsOf(name), options, TWO.withVerbose(true)).close())[0];
            assertEquals(StudiesTest.textOf(FOLDER.resolve("messages.txt"), name + "." + what), said.lines().filter(l -> l.startsWith("  bartMachine CV")).toList());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"plain", "mixed", "cloglog"})
    void theCovariateTestIsRs(String name) throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        Map<String, List<String>> tests = new LinkedHashMap<>();
        tests.put("x1", List.of("x1"));
        tests.put("all", List.of());
        tests.put("stop", name.equals("mixed") ? List.of("x1") : List.of("x1", "x2"));
        if (name.equals("mixed")) {
            tests.put("linear", List.of("x2"));
            tests.put("groups", List.of("g"));
        }
        for (Map.Entry<String, List<String>> t : tests.entrySet()) {
            boolean stop = t.getKey().equals("stop");
            for (int threads = 1; threads <= 2; threads++) {
                PermutationTest test = Bart.covImportanceTest(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name), t.getValue(), stop ? 19 : 5,
                        stop ? 0.15 : Double.NaN, RunOptions.threads(threads));
                same(want, "test_" + t.getKey() + ".fit", test.fit());
                same(want, "test_" + t.getKey() + ".permuted_fits", test.permutedFits());
                same(want, "test_" + t.getKey() + ".p_value", test.pValue());
                try (Figure figure = Plots.covImportanceTestOrdinal(test, "title")) {
                    assertTrue(figure.json().contains("Null Samples of Ranked Probability Scores"));
                }
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"plain", "mixed", "cloglog"})
    void partialDependenceIsRs(String name) throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        try (ExtendedModel model = Bart.bartMachineOrdinal(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name), TWO)) {
            for (Map.Entry<String, String> j : (name.equals("mixed") ? Map.of("pd", "x1", "pd_linear", "x2") : Map.of("pd", "x1")).entrySet()) {
                double[] values = want.get(j.getKey() + ".values");
                OrdinalPartialDependence pd = model.pdPlot(ExtendedTest.all(), j.getValue(), values);
                assertEquals(LABELS, List.copyOf(pd.averages().keySet()));
                same(want, j.getKey() + ".averages", pd.averages().values().stream().flatMapToDouble(m -> Arrays.stream(m.toArray())).toArray());
                same(want, j.getKey() + ".latent", pd.latent().toArray());
                pd.figure().close();
                assertNull(model.pdPlot(ExtendedTest.all(), j.getValue(), values, 0.9, false, TWO).figure());
            }
            assertThrows(IllegalArgumentException.class, () -> model.pdPlot(ExtendedTest.all(), "g", new double[] {0.5}));
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"plain", "mixed", "cloglog"})
    void importanceAndSelectionAreRs(String name) throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        List<String> features = name.equals("mixed") ? List.of("x1") : List.of("x1", "x2", "g_a", "g_b", "g_c");
        for (CountType type : CountType.values()) {
            VariableImportance r = Bart.investigateVarImportance(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name), 3, 5, type, TWO);
            assertEquals(features, r.featureNames());
            same(want, type == CountType.SPLITS ? "inclusion" : "inclusion_trees", r.inclusion().toArray());
        }
        Interactions pairs = Bart.interactionInvestigator(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name), 3, 5, TWO);
        same(want, "interactions.mean", pairs.mean().toArray());
        same(want, "interactions.sd", pairs.sd().toArray());
        VariableSelection s = Bart.varSelectionByPermute(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name), new SelectionOptions(2, 19, 5, 0.05), TWO);
        same(want, "select.inclusion", s.inclusion());
        same(want, "select.chosen", List.of(s.local(), s.globalMax(), s.globalSe()).stream()
                .flatMapToDouble(rule -> features.stream().mapToDouble(f -> rule.contains(f) ? 1 : 0)).toArray());
        VariableSelectionCv cv = Bart.varSelectionByPermuteCv(ExtendedTest.all(), response(), LABELS, OPTIONS, partsOf(name),
                new SelectionCvOptions(3, null, 2, 19, 5, 0.05, 10, 0.5), TWO);
        same(want, "selection.error_by_method", cv.errorByMethod().toArray());
        same(want, "selection.best_method", cv.bestMethod().ordinal());
        same(want, "selection.important_vars_cv", cv.importantVars().stream().mapToDouble(features::indexOf).toArray());
    }

    @Test
    void errors() throws IOException {
        String[] y = response();
        DataTable data = ExtendedTest.all();
        assertThrows(IllegalArgumentException.class, () -> Bart.kFoldCv(data, y, LABELS, OPTIONS, ExtendedOptions.defaults(), Grid.builder().nu(3).build(), 3, Loss.RPS, TWO));
        assertThrows(IllegalArgumentException.class, () -> Bart.kFoldCv(data, y, List.of("low", "mid", "top"), OPTIONS, ExtendedOptions.defaults(), Grid.builder().build(), 3,
                Loss.RPS, TWO));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineCV(data, y, LABELS, OPTIONS, partsOf("cloglog"), CvOptions.builder().kCvs(1, 2).build(), TWO));
        double[] numbers = IntStream.range(0, y.length).mapToDouble(i -> i).toArray();
        assertThrows(IllegalArgumentException.class, () -> Bart.kFoldCv(data, Response.numeric(numbers), OPTIONS, Grid.builder().build(), 3, Loss.RPS, 0.5, TWO));
        try (ExtendedModel other = Bart.bartMachineExtended(data, Response.numeric(numbers), OPTIONS, ExtendedOptions.builder().linearCovariates("x2").build(), TWO)) {
            assertThrows(IllegalStateException.class, () -> other.pdPlot(data, "x1", new double[] {0.5}));
        }
    }
}
