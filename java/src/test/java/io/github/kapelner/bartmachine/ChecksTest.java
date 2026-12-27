package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.IntStream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * The checks of the assumptions about the noise, the list of summary(), glance(), tidy() and augment() against bindings/reference/checks
 * (make_checks_reference.R): every number equal, but the p-values of R's own shapiro.test() and t.test().
 */
class ChecksTest {
    private static final Path FOLDER = Reference.DIRECTORY.resolve("checks");
    private static final RunOptions TWO = RunOptions.threads(2);
    private static final List<String> TESTS = List.of("breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups",
            "bart_groups", "morans_i", "bart_coordinates", "shapiro_wilk", "t_test_mean_zero");
    private static final HomoskedasticityOptions QUICK = new HomoskedasticityOptions(List.of(), "in_sample", 5, 19, 5, 3, "yhats", true);

    private static Map<String, double[]> numbers(String name) throws IOException {
        return NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
    }

    private static void same(Map<String, double[]> want, String name, AssumptionChecks got, double tolerance) {
        List<AssumptionTest> tests = got.tests();
        assertArrayEquals(want.get(name + ".test"), tests.stream().mapToDouble(t -> TESTS.indexOf(t.test())).toArray(), name);
        assertArrayEquals(want.get(name + ".statistic"), tests.stream().mapToDouble(AssumptionTest::statistic).toArray(), tolerance, name);
        double[] none = new double[tests.size()];
        Arrays.fill(none, Double.NaN);
        assertArrayEquals(want.getOrDefault(name + ".df", none), tests.stream().mapToDouble(AssumptionTest::df).toArray(), name);
        assertArrayEquals(want.get(name + ".p_value"), tests.stream().mapToDouble(AssumptionTest::pValue).toArray(), tolerance, name);
        assertArrayEquals(want.get(name + ".n"), tests.stream().mapToDouble(AssumptionTest::n).toArray(), name);
        assertArrayEquals(want.get(name + ".residuals"), got.residuals(), name);
    }

    /** Every number of the reference is there, and nothing else is but the time of the build and, of a loaded model, the threads. */
    private static void sameSummary(Map<String, double[]> want, String name, SummaryValues got) {
        List<String> names = new ArrayList<>(got.values().names());
        for (Map.Entry<String, double[]> e : want.entrySet()) {
            if (e.getKey().startsWith(name + ".")) {
                String what = e.getKey().substring(name.length() + 1);
                double tolerance = what.endsWith("_p_val") ? 1e-9 * e.getValue()[0] : 0;
                if (tolerance > 0) {
                    assertArrayEquals(e.getValue(), got.values().get(what), tolerance, e.getKey());
                } else {
                    assertArrayEquals(e.getValue(), got.values().get(what), e.getKey());
                }
                names.remove(what);
            }
        }
        names.removeAll(List.of("time_to_build", "num_cores"));
        assertEquals(List.of(), names);
        assertEquals(Bart.engineVersion(), got.version());
    }

    @Test
    void theChecksAreRs() throws IOException {
        Map<String, double[]> want = numbers("regression");
        Reference r = new Reference("regression");
        double[] y = r.response.values();
        IndependenceOptions independence = IndependenceOptions.defaults().withOrder(want.get("order")).withGroups(r.factorOf("group"))
                .withCoordinates(new Matrix(y.length, 2, concat(r.numbersOf("x1"), r.numbersOf("x2")))).withPermutations(99, 19, 5).withSeed(4);
        try (BartModel model = r.fit(2)) {
            for (int threads : new int[] {1, 3}) {
                List<Double> shares = new ArrayList<>();
                RunOptions run = RunOptions.threads(threads).withProgress(shares::add);
                AssumptionChecks h = model.checkAssumptionHomoskedasticity(r.data, QUICK, run);
                same(want, "homoskedasticity", h, 0);
                for (int i = 0; i < y.length; i++) {
                    assertEquals(y[i], h.fitted()[i] + h.residuals()[i], 1e-12);
                }
                HomoskedasticityOptions outOfFold = QUICK.withResiduals("out_of_fold").withKFolds(4);
                AssumptionChecks folds = model.checkAssumptionHomoskedasticity(r.data, outOfFold, run);
                same(want, "homoskedasticity_folds", folds, 0);
                // the plot shows the residuals that were tested, against their fitted values or the response
                for (AssumptionChecks checks : List.of(h, folds)) {
                    try (Figure figure = checks.figure(); Figure same = Plots.checkAssumptionHomoskedasticity(checks.fitted(), checks.residuals(), true)) {
                        assertEquals(same.json(), figure.json());
                    }
                }
                double[] actual = IntStream.range(0, y.length).mapToDouble(i -> folds.fitted()[i] + folds.residuals()[i]).toArray();
                try (Figure figure = model.checkAssumptionHomoskedasticity(r.data, outOfFold.withTests("white").withHeteroPlot("ys"), run).figure();
                        Figure same = Plots.checkAssumptionHomoskedasticity(actual, folds.residuals(), false)) {
                    assertEquals(same.json(), figure.json());
                }
                assertTrue(!shares.isEmpty());
                same(want, "independence", model.checkAssumptionIndependence(independence, run), 0);
            }
            AssumptionChecks white = model.checkAssumptionHomoskedasticity(r.data, QUICK.withTests("white"), TWO);
            assertEquals(List.of(white.test("white")), white.tests());
            assertThrows(IllegalArgumentException.class, () -> white.test("bart"));
            AssumptionChecks some = model.checkAssumptionIndependence(independence.withTests("morans_i", "ljung_box").withMaxLag(3).withKNeighbors(4), TWO);
            same(want, "independence_some", some, 0);
            assertEquals(List.of("order", "coordinates"), some.tests().stream().map(AssumptionTest::structure).toList());
            assertNull(some.fitted());
            List<String> groups = r.factorOf("group");
            int[] numbers = groups.stream().mapToInt(g -> -5 + 10 * List.of("blue", "green", "red").indexOf(g)).toArray();
            AssumptionChecks byNumber = model.checkAssumptionIndependence(IndependenceOptions.defaults().withGroups(numbers).withPermutations(99, 19, 5).withSeed(4), TWO);
            assertEquals(want.get("independence.p_value")[3], byNumber.test("groups").pValue());
            assertEquals(want.get("independence.p_value")[4], byNumber.test("bart_groups").pValue());
            AssumptionChecks normality = model.checkAssumptionErrorNormality();
            same(want, "normality", normality, 1e-9);
            assertEquals("", normality.tests().get(0).structure());

            PlotsTest.check(normality.figure(), "Assessment of Normality");
            AssumptionChecks noFigure = model.checkAssumptionErrorNormality(false);
            assertNull(noFigure.figure());
            same(want, "normality", noFigure, 1e-9);
            PlotsTest.check(white.figure(), "Fitted Values");
            PlotsTest.check(model.checkAssumptionHomoskedasticity(r.data, QUICK.withTests("white").withHeteroPlot("ys"), TWO).figure(), "Actual Values");
            AssumptionChecks plain = model.checkAssumptionHomoskedasticity(r.data, QUICK.withPlot(false), TWO);
            assertNull(plain.figure());
            same(want, "homoskedasticity", plain, 0);
            assertNull(some.figure());
            assertMessage("yhats", () -> QUICK.withHeteroPlot("x"));
            assertMessage("out_of_fold", () -> QUICK.withResiduals("x"));
            assertMessage("kFolds", () -> QUICK.withKFolds(1));

            assertMessage("there is no test", () -> model.checkAssumptionHomoskedasticity(r.data, QUICK.withTests("levene"), TWO));
            assertMessage("ljung_box", () -> model.checkAssumptionHomoskedasticity(r.data, QUICK.withTests("ljung_box"), TWO));
            assertMessage("structure", () -> model.checkAssumptionIndependence(IndependenceOptions.defaults(), TWO));
            assertMessage("per training row", () -> model.checkAssumptionIndependence(IndependenceOptions.defaults().withOrder(1, 2), TWO));
            assertThrows(BartInterruptedException.class, () -> model.checkAssumptionHomoskedasticity(r.data, QUICK, TWO.withProgress(share -> false)));
            try (BartModel loaded = BartModel.fromBytes(model.toBytes())) {
                assertMessage("loaded model", () -> loaded.checkAssumptionErrorNormality());
                assertMessage("loaded model", () -> loaded.checkAssumptionIndependence(independence, TWO));
            }
        }
    }

    /** The functions have R's names, and no others for the same. */
    @Test
    void theNamesBeforeRsAreGone() {
        List<String> old = List.of("fit", "fitCv", "fitOrdinal", "fitCausal", "fitSurvival", "fitCompetingRisks", "fitRecurrent", "fitHurdle", "modelArray",
                "averagePrediction", "crossValidate", "selectVariables", "selectVariablesCv", "modelMatrix", "buildInfo", "load", "save", "probabilities",
                "probabilityDraws", "classify", "causalEffects", "eventCurves", "recurrent", "hurdle", "hazardRatio", "posterior", "credibleIntervals",
                "predictionIntervals", "partialDependence", "multiclassPartialDependence", "sigsqs", "splitCounts", "inclusionProportions", "linearPart",
                "cutpoints", "aftSurvival", "nodeTable", "sameLeaf", "projectionWeights", "scaledProjectionWeights", "convergenceDiagnostics", "acceptance",
                "yVsYhat", "summaryText", "results", "residuals", "checkHomoskedasticity", "checkIndependence", "checkErrorNormality",
                "residualsQq", "residualsVs", "sigsqHistogram", "variableImportance", "interactions", "permutationTest", "multiclassPermutationTest", "variableSelection");
        for (Class<?> c : List.of(Bart.class, BartModel.class, MulticlassModel.class, ExtendedModel.class, WrapperModel.class, BcfModel.class, Plots.class)) {
            assertEquals(List.of(), Arrays.stream(c.getMethods()).map(java.lang.reflect.Method::getName).filter(old::contains).toList(), c.getName());
        }
        // these stay as names of plots of given numbers, but are no functions of Bart or of a multiclass model
        for (Class<?> c : List.of(Bart.class, MulticlassModel.class)) {
            assertTrue(Arrays.stream(c.getMethods()).noneMatch(m -> List.of("variableImportance", "interactions", "permutationTest").contains(m.getName())));
        }
    }

    /** bart_predict_for_test_data() of the training data has the errors of summary() */
    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void thePredictionsOfTestDataAreRs(String name) throws IOException {
        Map<String, double[]> want = numbers(name);
        Reference r = new Reference(name);
        try (BartModel model = r.fit(2); BartModel loaded = BartModel.fromBytes(model.toBytes())) {
            if (name.equals("regression")) {
                TestPredictions got = loaded.bartPredictForTestData(r.data, r.response.values());
                assertArrayEquals(model.predict(r.data), got.yHat());
                double[] y = r.response.values();
                assertArrayEquals(IntStream.range(0, y.length).mapToDouble(i -> y[i] - got.yHat()[i]).toArray(), got.e());
                assertTrue(got.yHatLabels() == null && got.pHat() == null && got.classificationErrors() == null);
                assertEquals(want.get("summary.L1_err")[0], got.regressionErrors().l1(), 1e-9);
                assertEquals(want.get("summary.L2_err")[0], got.regressionErrors().l2(), 1e-9);
                assertEquals(want.get("summary.rmse")[0], got.regressionErrors().rmse(), 1e-9);
                assertEquals(want.get("summary.PseudoRsq")[0], got.regressionErrors().pseudoRsq(), 1e-9);
                assertThrows(IllegalStateException.class, () -> loaded.bartPredictForTestData(r.data, new String[r.data.rows()]));
                assertThrows(IllegalArgumentException.class, () -> loaded.bartPredictForTestData(r.data, new double[2]));
                return;
            }
            ClassLabels labels = r.response.classLabels();
            String[] y = Arrays.stream(r.response.values()).mapToObj(v -> v == 1 ? labels.positive() : labels.negative()).toArray(String[]::new);
            assertArrayEquals(model.bartPredictForTestData(r.data, y).yHatLabels(), loaded.bartPredictForTestData(r.data, y).yHatLabels());
            try (BartModel unnamed = BartModel.fromBytes(model.toBytes(2))) {
                assertThrows(IllegalStateException.class, () -> unnamed.bartPredictForTestData(r.data, y));
            }
            for (double rule : new double[] {0.5, 0.7}) {
                TestPredictions got = rule == 0.5 ? model.bartPredictForTestData(r.data, y) : model.bartPredictForTestData(r.data, y, rule, TWO);
                assertArrayEquals(model.predict(r.data), got.pHat());
                assertArrayEquals(model.predictClass(r.data, rule), got.yHatLabels());
                assertTrue(got.yHat() == null && got.e() == null && got.regressionErrors() == null);
                // R's confusion matrix, column by column with the errors in the last row and column
                double[] confusion = model.summaryValues(rule).values().get("confusion_matrix");
                int[][] counts = got.classificationErrors().counts();
                assertArrayEquals(new double[] {confusion[0], confusion[1], confusion[3], confusion[4]},
                        new double[] {counts[0][0], counts[1][0], counts[0][1], counts[1][1]});
            }
            assertArrayEquals(want.get("summary.confusion_matrix"), model.summaryValues().values().get("confusion_matrix"));
            String[] other = y.clone();
            other[0] = "zebra";
            assertMessage("new_y has levels the model was not trained on: zebra", () -> model.bartPredictForTestData(r.data, other));
            assertThrows(IllegalArgumentException.class, () -> model.bartPredictForTestData(r.data, new double[r.data.rows()]));
        }
    }

    private static double[] concat(double[]... parts) {
        return Arrays.stream(parts).flatMapToDouble(Arrays::stream).toArray();
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void summaryGlanceAndTidyAreRs(String name) throws IOException {
        Map<String, double[]> want = numbers(name);
        boolean regression = name.equals("regression");
        try (BartModel model = new Reference(name).fit(2); BartModel loaded = BartModel.fromBytes(model.toBytes())) {
            SummaryValues summary = model.summaryValues();
            sameSummary(want, "summary", summary);
            assertEquals(name, summary.predType());
            assertEquals("f(x)", summary.rhatOf());
            assertTrue(summary.values().scalar("time_to_build") >= 0);
            sameSummary(want, "summary_loaded", loaded.summaryValues());
            Glance g = model.glance();
            Map<String, Double> row = new LinkedHashMap<>();
            row.put("nobs", g.nobs());
            row.put("num_predictors", (double) g.numPredictors());
            row.put("num_trees", (double) g.numTrees());
            row.put("num_samples", (double) g.numSamples());
            row.put("num_chains", (double) g.numChains());
            row.put("rhat", g.rhat());
            row.put("sigma", g.sigma());
            row.put("rmse", g.rmse());
            row.put("r.squared", g.rSquared());
            row.put("misclassification_error", g.misclassificationError());
            row.forEach((what, value) -> assertEquals(want.getOrDefault("glance." + what, new double[] {Double.NaN})[0], value, what));
            assertEquals(name, g.predType());
            assertTrue(Double.isNaN(loaded.glance().nobs()) && Double.isNaN(loaded.glance().rmse()));
            for (boolean trees : new boolean[] {false, true}) {
                String of = trees ? "tidy_trees." : "tidy.";
                List<FeatureUse> tidy = trees ? model.tidy(CountType.TREES) : model.tidy();
                assertArrayEquals(want.get(of + "term"), tidy.stream().mapToDouble(f -> model.featureNames().indexOf(f.term())).toArray());
                assertArrayEquals(want.get(of + "inclusion_proportion"), tidy.stream().mapToDouble(FeatureUse::inclusionProportion).toArray());
                assertArrayEquals(want.get(of + "count"), tidy.stream().mapToDouble(FeatureUse::count).toArray());
            }
            if (!regression) {
                assertMessage("regression", () -> model.checkAssumptionErrorNormality());
                assertThrows(IllegalArgumentException.class, () -> model.summaryValues(1));
            }
        }
    }

    @Test
    void tidyAndAugmentOfACausalModelAreRs() throws IOException {
        Map<String, double[]> want = numbers("causal");
        WrapperTest.read();
        double[] treatment = WrapperTest.numbers("treatment", 0, WrapperTest.rows());
        BartOptions options = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7).build();
        try (WrapperModel loaded = (WrapperModel) Bart.bartMachineLoad(Reference.DIRECTORY.resolve("wrappers/causal.bart"));
                WrapperModel fitted = WrapperTest.fit("causal", options, WrapperOptions.defaults(), TWO);
                WrapperModel hurdle = (WrapperModel) Bart.bartMachineLoad(Reference.DIRECTORY.resolve("wrappers/hurdle.bart"))) {
            for (String name : List.of("tidy", "tidy_80")) {
                List<AverageEffect> t = loaded.tidy(name.equals("tidy") ? 0.95 : 0.8);
                assertEquals(List.of("ATE", "ATT", "ATC"), t.stream().map(AverageEffect::term).toList());
                assertArrayEquals(want.get(name + ".estimate"), t.stream().mapToDouble(AverageEffect::estimate).toArray());
                assertArrayEquals(want.get(name + ".std.error"), t.stream().mapToDouble(AverageEffect::stdError).toArray());
                assertArrayEquals(want.get(name + ".conf.low"), t.stream().mapToDouble(AverageEffect::confLow).toArray());
                assertArrayEquals(want.get(name + ".conf.high"), t.stream().mapToDouble(AverageEffect::confHigh).toArray());
                assertArrayEquals(want.get(name + ".n"), t.stream().mapToDouble(AverageEffect::n).toArray());
            }
            Map<String, double[]> columns = fitted.augment(treatment);
            Results fit = fitted.fitResults();
            assertEquals(List.of("treatment", "fitted", "mu_0", "mu_1", "cate", "cate_sd", "cate_lower", "cate_upper", "flagged"),
                    List.copyOf(columns.keySet()));
            assertArrayEquals(fit.get("cate_mean"), columns.get("cate"));
            for (int i = 0; i < treatment.length; i++) {
                assertEquals(fit.get(treatment[i] == 1 ? "mu_1" : "mu_0")[i], columns.get("fitted")[i]);
            }
            assertMessage("training rows", () -> loaded.augment(treatment));
            assertMessage("1 values", () -> fitted.augment(new double[1]));
            assertMessage("causal", () -> hurdle.tidy(0.95));
        }
    }

    @Test
    void theOtherModelsSummariesAreRs() throws IOException {
        Map<String, double[]> want = numbers("extended");
        ExtendedTest.read();
        for (String name : List.of("mixed", "mixed_class", "censored", "ordinal", "heteroskedastic")) {
            ExtendedModel[] model = new ExtendedModel[1];
            String[] printed = StudiesTest.printed(() -> model[0] = ExtendedTest.fit(name, TWO.withVerbose(true)));
            try (ExtendedModel m = model[0]) {
                assertEquals(StudiesTest.textOf(FOLDER.resolve("messages.txt"), name), Arrays.asList(printed[0].replaceFirst("\n$", "").split("\n", -1)));
                assertEquals("", printed[1]);
                assertArrayEquals(new String[] {"", ""}, StudiesTest.printed(() -> ExtendedTest.fit(name, TWO).close()));
                sameSummary(want, "summary_" + name, m.summaryValues());
                String predType = name.equals("ordinal") ? "ordinal" : name.equals("mixed_class") ? "classification" : "regression";
                assertEquals(predType, m.summaryValues().predType());
                assertEquals(predType, m.glance().predType());
                assertEquals(80, m.glance().nobs());
                if (name.equals("mixed")) { // R's plot_y_vs_yhat() of such a model
                    double[] y = WrapperTest.csvOf(Reference.DIRECTORY.resolve("wrappers/data.csv")).get("y").stream().mapToDouble(Double::parseDouble).toArray();
                    Results at = m.predict(ExtendedTest.all(), 0.95, false, TWO);
                    Intervals future = new Intervals(at.get("prediction_lower"), at.get("prediction_upper"));
                    try (Figure figure = Plots.plotYVsYhat(y, at.get("mean"), future, Plots.IntervalKind.PREDICTION, 0.95, true)) {
                        assertTrue(figure.png(300, 200, 1).length > 1000);
                    }
                }
                if (predType.equals("regression")) {
                    AssumptionChecks normality = m.checkAssumptionErrorNormality();
                    PlotsTest.check(normality.figure(), "Assessment of Normality");
                    assertNull(m.checkAssumptionErrorNormality(false).figure());
                    List<AssumptionTest> tests = normality.tests();
                    String of = "normality_" + name;
                    assertArrayEquals(want.get(of + ".test"), tests.stream().mapToDouble(t -> TESTS.indexOf(t.test())).toArray(), name);
                    for (int i = 0; i < tests.size(); i++) {
                        assertEquals(want.get(of + ".statistic")[i], tests.get(i).statistic(), 1e-9 * Math.abs(want.get(of + ".statistic")[i]), name);
                        assertEquals(want.get(of + ".p_value")[i], tests.get(i).pValue(), 1e-9 * want.get(of + ".p_value")[i], name);
                        assertEquals(want.get(of + ".n")[i], tests.get(i).n(), name);
                    }
                    assertArrayEquals(want.get(of + ".residuals"), normality.residuals(), 1e-12, name);
                    try (BartModel trees = m.trees()) {
                        assertMessage("linear part", () -> trees.checkAssumptionHomoskedasticity(ExtendedTest.all(), QUICK, TWO));
                    }
                } else {
                    assertMessage("regression", () -> m.checkAssumptionErrorNormality());
                }
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"interval", "ordinal_cloglog"})
    void theMessagesOfTheOtherAdditionsAreRs(String name) throws IOException {
        ExtendedTest.read();
        String[] printed = StudiesTest.printed(() -> ExtendedTest.fit(name, TWO.withVerbose(true)).close());
        assertEquals(StudiesTest.textOf(FOLDER.resolve("messages.txt"), name), Arrays.asList(printed[0].replaceFirst("\n$", "").split("\n", -1)));
        assertArrayEquals(new String[] {"", ""}, StudiesTest.printed(() -> ExtendedTest.fit(name, TWO).close()));
    }

    /** pd_plot(), investigate_var_importance() and cov_importance_test() of a multiclass model */
    @ParameterizedTest
    @ValueSource(strings = {"sequential", "probit_independent", "probit"})
    void multiclassStudiesAreRs(String method) throws IOException {
        MulticlassTest.read();
        Map<String, double[]> want = numbers("multiclass");
        DataTable data = MulticlassTest.table(0, MulticlassTest.rows());
        Response response = Response.classes(MulticlassTest.y());
        double[] values = want.get("pd_" + method + ".values");
        try (MulticlassModel model = Bart.bartMachineMulticlass(data, response, MulticlassTest.options, MulticlassTest.optionsOf(method), TWO);
                MulticlassModel loaded = MulticlassModel.fromBytes(model.toBytes())) {
            for (MulticlassModel m : List.of(model, loaded)) {
                MulticlassPartialDependence pd = m.pdPlot(data, "x1", values, 0.9, m == model, m == model ? 1 : 3);
                Map<String, Matrix> averages = pd.averages();
                assertArrayEquals(values, pd.values());
                if (m == model) {
                    PlotsTest.check(pd.figure(), "mid");
                } else {
                    assertNull(pd.figure());
                }
                assertEquals(m.classLabels(), List.copyOf(averages.keySet()));
                assertArrayEquals(want.get("pd_" + method + ".draws"), concat(averages.values().stream().map(Matrix::toArray).toArray(double[][]::new)));
                for (boolean trees : new boolean[] {false, true}) {
                    String name = (trees ? "importance_trees_" : "importance_") + method;
                    MulticlassImportance importance = trees ? m.investigateVarImportance(CountType.TREES) : m.investigateVarImportance();
                    int[] order = Arrays.stream(want.get(name + ".term")).mapToInt(t -> (int) t).toArray();
                    assertEquals(importance.featureNames().size(), order.length);
                    assertArrayEquals(want.get(name + ".mean"), Arrays.stream(order).mapToDouble(j -> importance.mean()[j]).toArray());
                    assertArrayEquals(want.get(name + ".by_forest"),
                            concat(Arrays.stream(order).mapToObj(j -> importance.byForest().column(j)).toArray(double[][]::new)));
                    assertEquals(switch (method) {
                        case "sequential" -> List.of("lo vs later", "mid vs later");
                        case "probit" -> List.of("hi", "mid");
                        default -> List.of("hi", "lo", "mid");
                    }, importance.forests());
                    PlotsTest.check(Plots.investigateVarImportance(importance, 2), importance.featureNames().get(order[0]));
                }
            }
            PlotsTest.check(model.pdPlot(data, "x1", values).figure(), "mid");
            assertMessage("no feature", () -> model.pdPlot(data, "x9", values));
            assertMessage("a row of averages", () -> Plots.pdPlotMulticlass(new double[1], model.pdPlot(data, "x1", values).averages(), 0.9, "x1"));
        }
        PermutationTest one = MulticlassModel.covImportanceTest(data, response, MulticlassTest.options, MulticlassTest.optionsOf(method), List.of("g"), 7, TWO);
        PermutationTest all = MulticlassModel.covImportanceTest(data, response, MulticlassTest.options, MulticlassTest.optionsOf(method), List.of(), 7,
                RunOptions.threads(1));
        sameTest(want, "test_g_" + method, one);
        sameTest(want, "test_all_" + method, all);
        if (method.equals("probit_independent")) { // the default method
            sameTest(want, "test_g_" + method, Bart.covImportanceTest(data, response, MulticlassTest.options, List.of("g"), 7, TWO));
            assertMessage("early stop", () -> Bart.covImportanceTest(data, response, MulticlassTest.options, List.of("g"), 7, 0.05, TWO));
        }
        PlotsTest.check(Plots.covImportanceTestMulticlass(one, "a test of g"), "a test of g");
    }

    private static void sameTest(Map<String, double[]> want, String name, PermutationTest got) {
        assertArrayEquals(want.get(name + ".fit"), new double[] {got.fit()}, name);
        assertArrayEquals(want.get(name + ".permuted_fits"), got.permutedFits(), name);
        assertArrayEquals(want.get(name + ".p_value"), new double[] {got.pValue()}, name);
    }

    @ParameterizedTest
    @ValueSource(strings = {"sequential", "probit_independent", "probit"})
    void multiclassSummariesAreRs(String method) throws IOException {
        MulticlassTest.read();
        try (MulticlassModel model = Bart.bartMachineMulticlass(MulticlassTest.table(0, MulticlassTest.rows()), Response.classes(MulticlassTest.y()),
                MulticlassTest.options, MulticlassTest.optionsOf(method), TWO)) {
            SummaryValues summary = model.summaryValues();
            sameSummary(numbers("multiclass"), "summary_" + method, summary);
            assertEquals(List.of("multiclass", method), List.of(summary.predType(), summary.multiclassMethod()));
            assertEquals(model.classLabels(), summary.classes());
            HeldOutData test = HeldOutData.of(MulticlassTest.table(0, MulticlassTest.rows()), reversed(MulticlassTest.y()));
            sameErrors(numbers("multiclass"), "errors_" + method, summary, model.summaryValues(test), model.summary(), model.summary(test));
        }
    }

    private static String[] reversed(String[] y) {
        return IntStream.range(0, y.length).mapToObj(i -> y[y.length - 1 - i]).toArray(String[]::new);
    }

    private static double[] reversed(double[] y) {
        return IntStream.range(0, y.length).mapToDouble(i -> y[y.length - 1 - i]).toArray();
    }

    /** The held-out errors of data given as test data, in the list and in the text. */
    private static void sameErrors(Map<String, double[]> want, String name, SummaryValues without, SummaryValues with, String textWithout, String textWith) {
        List<String> more = new ArrayList<>(with.values().names());
        more.removeAll(without.values().names());
        List<String> expected = want.keySet().stream().filter(key -> key.startsWith(name + ".")).map(key -> key.substring(name.length() + 1)).toList();
        assertEquals(3, expected.size());
        assertEquals(expected.stream().sorted().toList(), more.stream().sorted().toList());
        for (String what : more) {
            assertArrayEquals(want.get(name + "." + what), with.values().get(what), what);
        }
        assertTrue(textWith.contains("held-out statistics (n = " + (int) with.values().scalar("held_out_n")) && !textWith.contains("held-out error:"), textWith);
        assertTrue(textWithout.contains("held-out error:"), textWithout);
    }

    private static List<String> lines(String text) {
        return Arrays.stream(text.split("\n")).filter(line -> !line.startsWith("built in")).toList();
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theHeldOutErrorsAreRs(String name) throws IOException {
        Reference r = new Reference(name);
        try (BartModel model = r.fit(2)) {
            HeldOutData test = name.equals("regression") ? HeldOutData.of(r.data, reversed(r.response.values()))
                    : HeldOutData.of(r.data, reversed(Arrays.stream(r.response.values()).mapToObj(v -> v == 1 ? model.classLabels().positive()
                            : model.classLabels().negative()).toArray(String[]::new)));
            sameErrors(numbers(name), "errors", model.summaryValues(), model.summaryValues(test), model.summary(), model.summary(test));
            assertEquals(lines(java.nio.file.Files.readString(Reference.DIRECTORY.resolve(name + "/summary_held_out.txt"))),
                    lines(model.summary(new ClassLabels("0", "1"), 0.5, relabeled(name, r, test), TWO)));
            assertThrows(IllegalArgumentException.class, () -> HeldOutData.of(r.data, new double[1]));
        }
    }

    private static HeldOutData relabeled(String name, Reference r, HeldOutData test) {
        return name.equals("regression") ? test
                : HeldOutData.of(r.data, reversed(Arrays.stream(r.response.values()).mapToObj(v -> v == 1 ? "1" : "0").toArray(String[]::new)));
    }

    @Test
    void theHeldOutErrorsOfTheExtendedModelsAreRs() throws IOException {
        Map<String, double[]> want = numbers("extended");
        ExtendedTest.read();
        Map<String, List<String>> columns = WrapperTest.csvOf(Reference.DIRECTORY.resolve("wrappers/data.csv"));
        double[] y = columns.get("y").stream().mapToDouble(Double::parseDouble).toArray();
        double[] time = columns.get("time").stream().mapToDouble(Double::parseDouble).toArray();
        for (String name : List.of("mixed", "mixed_class", "ordinal", "heteroskedastic", "of_log")) {
            HeldOutData test = switch (name) {
                case "mixed_class" -> HeldOutData.of(ExtendedTest.all(), reversed(columns.get("event").toArray(String[]::new)));
                case "ordinal" -> HeldOutData.of(ExtendedTest.all(),
                        reversed(Arrays.stream(y).mapToObj(v -> v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high").toArray(String[]::new)));
                default -> HeldOutData.of(ExtendedTest.all(), reversed(name.equals("of_log") ? time : y));
            };
            try (ExtendedModel m = ExtendedTest.fit(name, TWO)) {
                sameErrors(want, "errors_" + name, m.summaryValues(), m.summaryValues(test), m.summary(), m.summary(test));
                assertEquals(name.equals("of_log"), m.summary(test).contains("on the scale of y"));
            }
        }
        try (ExtendedModel m = ExtendedTest.fit("censored", TWO)) {
            assertTrue(!m.summary().contains("held-out error:"));
            assertMessage("censored", () -> m.summary(HeldOutData.of(ExtendedTest.all(), y)));
        }
    }

    @Test
    void theBuildOfTheLibrary() {
        Map<String, String> info = Bart.bartMachineBuildInfo();
        assertEquals(List.of("version", "compiler", "openmp", "kernels", "fast_math"), List.copyOf(info.keySet()));
        assertEquals(Bart.engineVersion(), info.get("version"));
    }

    @Test
    void theChoiceOfAGpu() {
        try {
            Bart.setBartMachineGpu("off");
            assertEquals("CPU (no GPU was asked for)", Bart.bartMachineGpuStatus());
            Bart.setBartMachineGpu();
            assertTrue(!Bart.bartMachineGpuStatus().isEmpty());
            Bart.bartMachineGpuDevices().forEach(gpu -> assertTrue(gpu.memory() > 0));
            assertMessage("gpu must be auto, off", () -> Bart.setBartMachineGpu("cuda"));
        } finally {
            Bart.setBartMachineGpu("off");
        }
    }

    private static void assertMessage(String part, Runnable action) {
        String message = assertThrows(IllegalArgumentException.class, action::run).getMessage();
        assertTrue(message.contains(part), message);
    }
}
