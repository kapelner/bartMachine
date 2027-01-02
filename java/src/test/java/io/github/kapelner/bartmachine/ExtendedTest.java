package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.stream.IntStream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * The models whose sampler does more than the trees and the causal forests against bindings/reference/extended (make_extended_reference.R): the same
 * files, numbers and texts, as cpp_tests/test_extended.py checks through the C interface.
 */
class ExtendedTest {
    private static final Path FOLDER = Reference.DIRECTORY.resolve("extended");
    private static final RunOptions TWO = RunOptions.threads(2);
    private static final BartOptions OPTIONS = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7).build();
    private static final BartOptions LOG = OPTIONS.toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build();
    private static final List<String> LABELS = List.of("low", "mid", "high");
    // read where they are declared: other test classes use all() and fit() too, and may run first
    private static final Map<String, List<String>> columns = read();
    private static final double[] y = numbers("y");
    private static final int n = y.length;

    private static Map<String, List<String>> read() {
        try {
            return WrapperTest.csvOf(Reference.DIRECTORY.resolve("wrappers/data.csv"));
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    private static double[] numbers(String name) {
        return Reference.numbers(columns.get(name));
    }

    /** The rows given; a group of "d" is one that the training data do not have. */
    private static DataTable table(List<String> groups, int... rows) {
        double[] x1 = numbers("x1"), x2 = numbers("x2");
        return DataTable.builder().numbers("x1", Arrays.stream(rows).mapToDouble(i -> x1[i]).toArray())
                .numbers("x2", Arrays.stream(rows).mapToDouble(i -> x2[i]).toArray()).factor("g", groups).build();
    }

    private static DataTable table(int... rows) {
        return table(Arrays.stream(rows).mapToObj(columns.get("g")::get).toList(), rows);
    }

    static DataTable all() {
        return table(IntStream.range(0, n).toArray());
    }

    private static void sameText(String name, String text) throws IOException {
        assertEquals(StudiesTest.textOf(FOLDER.resolve("messages.txt"), name),
                Arrays.asList(text.replaceAll("built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,").replaceFirst("\n$", "").split("\n", -1)), name);
    }

    private static double[] upper() {
        return IntStream.range(0, n).mapToDouble(i -> y[i] + (i % 3 == 0 ? 0.5 : 0)).toArray();
    }

    private static double[] logs() {
        try {
            return NodesTest.numbersOf(FOLDER.resolve("censored_response.txt")).get("log_time");
        } catch (IOException e) {
            throw new java.io.UncheckedIOException(e);
        }
    }

    private static boolean[] censored() {
        double[] event = numbers("event");
        boolean[] out = new boolean[n];
        for (int i = 0; i < n; i++) {
            out[i] = event[i] == 0;
        }
        return out;
    }

    static ExtendedModel fit(String name, RunOptions run) {
        ExtendedOptions.Builder e = ExtendedOptions.builder();
        Response numeric = Response.numeric(y);
        String[] levels = Arrays.stream(y).mapToObj(v -> v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high").toArray(String[]::new);
        return switch (name) {
            case "mixed" -> Bart.bartMachineExtended(all(), numeric, OPTIONS, e.linearCovariates("x2").randomIntercepts("g").build(), run);
            case "mixed_class" -> Bart.bartMachineExtended(all(), Response.classes(columns.get("event").toArray(String[]::new)), OPTIONS,
                    e.randomIntercepts("g").build(), run);
            case "censored" -> Bart.bartMachineExtended(all(), Response.numeric(logs()), OPTIONS, e.censored(censored()).build(), run);
            case "interval" -> Bart.bartMachineExtended(all(), numeric, OPTIONS, e.linearCovariates("x2").yUpper(upper()).build(), run);
            case "ordinal" -> Bart.bartMachineOrdinal(all(), levels, LABELS, OPTIONS, e.linearCovariates("x2").build(), run);
            case "ordinal_cloglog" -> Bart.bartMachineOrdinal(all(), levels, LABELS, OPTIONS,
                    e.ordinalLink(ExtendedOptions.OrdinalLink.CLOGLOG).build(), run);
            case "heteroskedastic" -> Bart.bartMachineExtended(all(), numeric, OPTIONS, e.heteroskedastic(true).numVarianceTrees(5).build(), run);
            case "heteroskedastic_prior" -> Bart.bartMachineExtended(all(), numeric, OPTIONS,
                    e.heteroskedastic(true).numVarianceTrees(5).variancePriorSd(0.5).build(), run);
            case "of_log" -> Bart.bartMachineExtended(all(), Response.numeric(numbers("time")), LOG, e.build(), run);
            case "of_log_mixed" -> Bart.bartMachineExtended(all(), Response.numeric(numbers("time")), LOG,
                    e.linearCovariates("x2").randomIntercepts("g").heteroskedastic(true).numVarianceTrees(5).build(), run);
            default -> throw new AssertionError(name);
        };
    }

    @ParameterizedTest
    @ValueSource(strings = {"mixed", "mixed_class", "censored", "interval", "ordinal", "ordinal_cloglog", "heteroskedastic", "heteroskedastic_prior", "of_log",
            "of_log_mixed"})
    void theExtendedModelsAreRs(String name) throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        byte[] file = Files.readAllBytes(FOLDER.resolve(name + ".bart"));
        ModelKind kind = switch (name) {
            case "mixed", "mixed_class" -> ModelKind.RANDOM_INTERCEPTS;
            case "censored" -> ModelKind.CENSORED;
            case "interval" -> ModelKind.LINEAR_PART;
            case "heteroskedastic", "heteroskedastic_prior" -> ModelKind.HETEROSKEDASTIC;
            case "of_log", "of_log_mixed" -> ModelKind.LOG_RESPONSE;
            default -> ModelKind.ORDINAL;
        };
        List<Double> shares = new ArrayList<>();
        try (ExtendedModel one = fit(name, RunOptions.threads(1).withProgress(shares::add))) {
            assertArrayEquals(file, one.toBytes());
            assertTrue(!shares.isEmpty() && shares.stream().allMatch(s -> 0 <= s && s <= 1));
        }
        boolean mixed = name.contains("mixed");
        int[] rows = {0, 1, 2, 3, 4, 5, 6, 7, 8, 0};
        List<String> groups = new ArrayList<>(Arrays.stream(rows).mapToObj(columns.get("g")::get).toList());
        if (mixed) {
            groups.set(9, "d"); // a group that the training data did not have
        }
        DataTable at = table(groups, rows);
        try (ExtendedModel fitted = fit(name, TWO); ExtendedModel loaded = assertInstanceOf(ExtendedModel.class, Bart.fromBytes(file))) {
            assertArrayEquals(file, fitted.toBytes());
            for (ExtendedModel m : List.of(fitted, loaded)) {
                assertArrayEquals(file, m.toBytes());
                assertEquals(kind, m.kind());
                assertEquals(100, m.numDraws());
                assertEquals(name.equals("mixed_class"), m.isClassification());
                assertEquals(name.equals("censored") || name.equals("interval"), m.isCensored());
                assertEquals(name.startsWith("heteroskedastic") || name.equals("of_log_mixed"), m.isHeteroskedastic());
                assertEquals(kind == ModelKind.LOG_RESPONSE, m.isLogResponse());
                assertEquals(kind == ModelKind.ORDINAL ? LABELS : m.isClassification() ? List.of("1", "0") : List.of(), m.labels());
                assertEquals(mixed ? "g" : null, m.randomIntercepts());
                assertEquals(mixed ? List.of("a", "b", "c") : List.of(), m.groups());
                assertEquals(want.containsKey("beta") ? List.of("x2") : List.of(), m.linearCovariates());
                Results got = m.predict(at, 0.95, true, TWO);
                for (String key : List.of("mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper", "sd_mean", "sd_draws", "class_probs",
                        "class")) {
                    assertEquals(want.containsKey(key), got.has(key), key);
                    if (got.has(key)) {
                        assertArrayEquals(want.get(key), got.get(key), key);
                    }
                }
                assertTrue(!m.predict(at, 0.95, false, RunOptions.threads(1)).has("draws"));
                if (m.isHeteroskedastic()) {
                    assertArrayEquals(want.get("sd_draws"), m.bartMachineGetSdPosterior(at).toArray());
                    assertArrayEquals(want.get("sd_mean"), m.bartMachineGetSdPosterior(at, TWO).rowMeans(), 1e-12);
                } else {
                    assertTrue(assertThrows(IllegalStateException.class, () -> m.bartMachineGetSdPosterior(at)).getMessage()
                            .contains("This model was not built with heteroskedastic"));
                }
                if (want.containsKey("beta") || want.containsKey("tau_sq")) {
                    Results part = m.getLinearPart();
                    for (String key : List.of("beta", "random_intercepts", "tau_sq")) {
                        assertEquals(want.containsKey(key), part.has(key), key);
                        if (part.has(key)) {
                            assertArrayEquals(want.get(key), part.get(key), key);
                        }
                    }
                } else {
                    assertMessage("neither", m::getLinearPart);
                }
                if (kind == ModelKind.ORDINAL) {
                    assertArrayEquals(want.get("cutpoints"), m.getCutpoints().toArray());
                    assertArrayEquals(Arrays.stream(want.get("class")).mapToObj(c -> LABELS.get((int) c)).toArray(), m.predictClass(at, TWO));
                } else {
                    assertMessage("ordinal", m::getCutpoints);
                    assertThrows(IllegalStateException.class, () -> m.predictClass(at, TWO));
                }
                if (name.equals("censored")) {
                    Results aft = m.bartMachineAftSurvival(at, new double[] {0.5, 1, 2}, true, Double.NaN, 0.95, true, TWO);
                    List<String> keys = want.keySet().stream().filter(k -> k.startsWith("aft.")).toList();
                    assertTrue(!keys.isEmpty());
                    keys.forEach(k -> assertArrayEquals(want.get(k), aft.get(k.substring(4)), k));
                } else if (!m.isCensored()) {
                    assertThrows(IllegalArgumentException.class, () -> m.bartMachineAftSurvival(at, new double[] {1}, false, Double.NaN, 0.95, false, TWO));
                }
                sameText(name + (m == fitted ? ".fit" : ".loaded"), m.summary());
                assertTrue(m.toString().contains(kind.label()));
                try (BartModel trees = m.trees()) {
                    assertEquals(3 - m.linearCovariates().size() - (m.randomIntercepts() == null ? 0 : 1), trees.trainingColumns().size());
                    assertTrue(Arrays.stream(trees.getVarCountsOverChain()).flatMapToInt(Arrays::stream).sum() > 0);
                }
            }
            double[] inSample = fitted.fitResults().get("in_sample_mean");
            double[] mean = fitted.predict(all(), 0.95, false, TWO).get("mean");
            if (kind == ModelKind.LOG_RESPONSE) { // that of the fit is on the scale of log(y), and the mean of y is above exp() of it
                assertTrue(IntStream.range(0, n).allMatch(i -> mean[i] > Math.exp(inSample[i])));
            } else {
                assertArrayEquals(inSample, mean, 1e-11);
            }
            assertTrue(loaded.fitResults().names().isEmpty());
            DataTable extra = DataTable.builder().numbers("x1", new double[] {0.5}).numbers("x2", new double[] {0.5}).factor("g", List.of("a"))
                    .numbers("extra", new double[1]).build();
            assertTrue(StudiesTest.printed(() -> fitted.predict(extra, 0.95, false, TWO.withVerbose(true)))[1].contains("    extra"));
            assertArrayEquals(new String[] {"", ""}, StudiesTest.printed(() -> fitted.predict(extra, 0.95, false, TWO)));
            String[] said = StudiesTest.printed(() -> fitted.predict(all(), 0.95, false, TWO.withVerbose(true)));
            assertEquals("", said[0]);
            if (name.equals("of_log_mixed")) { // a few extreme draws rule the means of two rows
                assertTrue(said[1].startsWith("Warning: The predictions of 2 of the 80 rows are posterior means that a few extreme draws rule"), said[1]);
            } else {
                assertEquals("", said[1]);
            }
        }
    }

    private static void sameDiagnostics(String name, ConvergenceDiagnostics d) throws IOException {
        Map<String, double[]> want = new java.util.HashMap<>();
        NodesTest.numbersOf(FOLDER.resolve("convergence.txt")).forEach((key, values) -> {
            if (key.startsWith(name + ".")) {
                want.put(key.substring(name.length() + 1), values);
            }
        });
        ConvergenceTest.sameValues(name, want, d);
        assertEquals(String.join("\n", StudiesTest.textOf(FOLDER.resolve("convergence_messages.txt"), name)) + "\n", d.text(), name);
    }

    @ParameterizedTest
    @ValueSource(strings = {"mixed", "mixed_class", "censored", "interval", "ordinal", "ordinal_cloglog", "heteroskedastic", "heteroskedastic_prior", "of_log",
            "of_log_mixed"})
    void theConvergenceDiagnosticsAreOfTheWholeModel(String name) throws IOException {
        try (ExtendedModel model = fit(name, TWO)) {
            sameDiagnostics(name, model.bartMachineConvergenceDiagnostics(all()));
            if (name.equals("mixed")) {
                sameDiagnostics("mixed_rows",
                        model.bartMachineConvergenceDiagnostics(all(), new ConvergenceOptions(0, null, 1.05, 0.2, 0.4, 1, 1).withRows(4, 0, 59, 21, 36), 1));
                assertMessage("training data", () -> model.bartMachineConvergenceDiagnostics(null, ConvergenceOptions.defaults(), 1));
                DataTable without = DataTable.builder().numbers("x1", numbers("x1")).factor("g", columns.get("g")).build();
                assertMessage("x2", () -> model.bartMachineConvergenceDiagnostics(without));
            }
        }
        if (List.of("mixed", "ordinal", "of_log").contains(name)) {
            try (ExtendedModel loaded = (ExtendedModel) Bart.fromBytes(Files.readAllBytes(FOLDER.resolve(name + ".bart")))) {
                sameDiagnostics(name + "_loaded", loaded.bartMachineConvergenceDiagnostics());
            }
        }
    }

    @Test
    void theCrossValidationOfALogResponseIsRs() throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve("of_log_cv.txt"));
        Response time = Response.numeric(numbers("time"));
        int[] folds = IntStream.range(0, n).map(i -> i % 3).toArray();
        assertEquals(BartOptions.ResponseTransform.NONE, OPTIONS.responseTransform());
        assertEquals(BartOptions.ResponseTransform.LOG, LOG.responseTransform());
        for (int threads : new int[] {1, 3}) {
            CrossValidation cv = Bart.kFoldCv(all(), time, LOG, Grid.builder().build(), folds, RunOptions.threads(threads));
            assertArrayEquals(want.get("cv.y_hat"), cv.predictions().toArray());
            assertArrayEquals(want.get("cv.L1_err"), cv.l1Err());
            assertArrayEquals(want.get("cv.L2_err"), cv.l2Err());
            assertArrayEquals(want.get("cv.rmse"), cv.rmse());
            assertArrayEquals(want.get("cv.PseudoRsq"), cv.pseudoRsq());
        }
        CvOptions grid = CvOptions.builder().numTreesCvs(5, 10).kCvs(2, 3).nuQCvs(new double[] {3, 0.9}).foldsVec(folds).build();
        try (CvFit<ExtendedModel> tuned = Bart.bartMachineExtendedCV(all(), time, LOG, grid, TWO)) {
            assertArrayEquals(want.get("tuned.stats"), java.util.stream.Stream.of("k", "nu", "q", "num_trees", "oos_error", "alpha")
                    .flatMapToDouble(name -> Arrays.stream(tuned.cvStats().get(name))).toArray());
            assertArrayEquals(want.get("tuned.mean"), tuned.model().predict(table(IntStream.range(0, 9).toArray()), 0.95, false, TWO).get("mean"));
            assertTrue(tuned.model().isLogResponse());
            assertArrayEquals(folds, tuned.folds());
        }
        CrossValidation hetero = Bart.kFoldCv(all(), time, LOG, ExtendedOptions.builder().heteroskedastic(true).numVarianceTrees(5).build(), Grid.builder().build(), folds,
                CvOptions.Loss.LOG_DENSITY, TWO);
        assertArrayEquals(want.get("cv_hetero.y_hat"), hetero.predictions().toArray());
        assertArrayEquals(want.get("cv_hetero.L1_err"), hetero.l1Err());
        assertArrayEquals(want.get("cv_hetero.L2_err"), hetero.l2Err());
        assertArrayEquals(want.get("cv_hetero.rmse"), hetero.rmse());
        assertArrayEquals(want.get("cv_hetero.PseudoRsq"), hetero.pseudoRsq());
        assertArrayEquals(want.get("cv_hetero.log_density"), hetero.logDensity());
        assertArrayEquals(want.get("cv_hetero.pointwise_log_density"), hetero.pointwiseLogDensity().toArray());
        CvOptions noise = CvOptions.builder().numTreesCvs(5, 10).kCvs(2, 3).nuQCvs(new double[] {3, 0.9}).foldsVec(folds).heteroskedasticCvs(false, true)
                .numVarianceTrees(5).build();
        try (CvFit<ExtendedModel> tuned = Bart.bartMachineExtendedCV(all(), time, LOG, noise, TWO);
                CvFit<BartModel> same = Bart.bartMachineCV(all(), time, LOG, noise, TWO)) {
            assertArrayEquals(want.get("tuned_hetero.stats"), java.util.stream.Stream.of("k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic")
                    .flatMapToDouble(name -> Arrays.stream(tuned.cvStats().get(name))).toArray());
            assertArrayEquals(want.get("tuned_hetero.mean"), tuned.model().predict(table(IntStream.range(0, 9).toArray()), 0.95, false, TWO).get("mean"));
            assertTrue(tuned.model().isLogResponse());
            assertEquals(tuned.cvStats().get("heteroskedastic")[0] == 1, tuned.model().isHeteroskedastic());
            assertTrue(same.model() == null && same.extended().isLogResponse());
        }
    }

    private static ExtendedModel withPrior(double sd) {
        return Bart.bartMachineExtended(all(), Response.numeric(y), OPTIONS, ExtendedOptions.builder().heteroskedastic(true).numVarianceTrees(5).variancePriorSd(sd).build(), TWO);
    }

    @Test
    void thePriorOfTheVarianceForest() throws IOException {
        try (ExtendedModel same = withPrior(1.5); ExtendedModel other = fit("heteroskedastic_prior", TWO)) {
            assertArrayEquals(Files.readAllBytes(FOLDER.resolve("heteroskedastic.bart")), same.toBytes());
            assertTrue(!same.summaryValues().values().has("variance_prior_sd") && other.summaryValues().values().get("variance_prior_sd")[0] == 0.5);
            Results values = same.summaryValues().values();  // the numbers are checked against R's with the summaries
            Glance glance = same.glance();
            assertTrue(Double.isNaN(values.scalar("sigsq_mean")) && Double.isNaN(glance.sigma()));
            double[] sds = same.predict(all(), 0.95, false, TWO).get("sd_mean");
            assertEquals(Arrays.stream(sds).min().getAsDouble(), values.scalar("noise_sd_min"));
            assertEquals(Arrays.stream(sds).max().getAsDouble(), values.scalar("noise_sd_max"));
            assertArrayEquals(new double[] {values.scalar("noise_sd_min"), values.scalar("noise_sd_median"), values.scalar("noise_sd_max")},
                    new double[] {glance.noiseSdMin(), glance.noiseSdMedian(), glance.noiseSdMax()});
            try (ExtendedModel loaded = ExtendedModel.fromBytes(same.toBytes())) {
                assertTrue(Double.isNaN(loaded.glance().noiseSdMax()));
            }
        }
        for (double wrong : new double[] {0, 0.001, 11, Double.NaN}) {
            assertMessage("between 0.01 and 10", () -> withPrior(wrong));
        }
        Response numeric = Response.numeric(y);
        ExtendedOptions alone = ExtendedOptions.builder().randomIntercepts("g").variancePriorSd(0.5).build();
        ExtendedOptions prior = ExtendedOptions.builder().variancePriorSd(0.5).build();
        CvOptions cv = CvOptions.builder().variancePriorSd(0.5).build();
        assertMessage("needs heteroskedastic", () -> Bart.bartMachineExtended(all(), numeric, OPTIONS, alone, TWO));
        assertMessage("needs heteroskedastic", () -> Bart.kFoldCv(all(), numeric, OPTIONS, prior, Grid.builder().build(), 3, CvOptions.Loss.RMSE, TWO));
        assertMessage("needs heteroskedastic", () -> Bart.bartMachineCV(all(), numeric, OPTIONS, cv, TWO));
    }

    @Test
    void whatALogResponseCannotDo() {
        ExtendedOptions none = ExtendedOptions.builder().build();
        Response time = Response.numeric(numbers("time"));
        double[] withZero = numbers("time");
        withZero[0] = 0;
        assertMessage("needs y > 0", () -> Bart.bartMachineExtended(all(), Response.numeric(withZero), LOG, none, TWO));
        assertMessage("for regression", () -> Bart.bartMachineExtended(all(), Response.classes(columns.get("event").toArray(String[]::new)), LOG, none, TWO));
        assertMessage("does not support censored",
                () -> Bart.bartMachineExtended(all(), time, LOG, ExtendedOptions.builder().censored(censored()).build(), TWO));
        assertMessage("bart_machine_extended", () -> Bart.bartMachine(all(), time, LOG, TWO));
        CvOptions cv = CvOptions.builder().build();
        assertMessage("bart_machine_extended", () -> Bart.bartMachineCV(all(), time, LOG, cv, TWO));
        assertMessage("response_transform", () -> Bart.bartMachineExtendedCV(all(), time, OPTIONS, cv, TWO));
    }

    @ParameterizedTest
    @ValueSource(strings = {"bcf", "bcf_given"})
    void theCausalForestsAreRs(String name) throws Exception {
        Map<String, double[]> want = NodesTest.numbersOf(FOLDER.resolve(name + ".txt"));
        assertEquals(200, BcfModel.defaultOptions().numTrees());
        assertEquals(500, BcfModel.defaultOptions().numBurnIn());
        assertEquals(1000, BcfModel.defaultOptions().numSamples());
        BartOptions options = BcfModel.defaultOptions().toBuilder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7).build();
        double[] scores = name.equals("bcf") ? null : Arrays.stream(numbers("x1")).map(v -> 0.3 + 0.4 * v).toArray();
        BcfOptions.Builder b = BcfOptions.builder().numEffectTrees(5);
        BcfOptions bcfOptions = scores == null ? b.build() : b.propensityScores(scores).build();
        double[] z = numbers("treatment");
        DataTable nine = table(IntStream.range(0, 9).toArray());
        double[] nineScores = scores == null ? null : Arrays.copyOf(scores, 9);
        byte[] file;
        try (BcfModel one = Bart.bartMachineBcf(all(), z, y, options, bcfOptions, RunOptions.threads(1))) {
            file = one.toBytes();
        }
        if (scores == null) { // R's file is too large to keep: its MD5 sum
            assertEquals(StudiesTest.textOf(FOLDER.resolve("messages.txt"), "bcf.md5").get(0),
                    HexFormat.of().formatHex(MessageDigest.getInstance("MD5").digest(file)));
        } else {
            assertArrayEquals(Files.readAllBytes(FOLDER.resolve(name + ".bart")), file);
        }
        try (BcfModel fitted = Bart.bartMachineBcf(all(), z, y, options, bcfOptions, TWO); BcfModel loaded = assertInstanceOf(BcfModel.class, Bart.fromBytes(file))) {
            for (BcfModel m : List.of(fitted, loaded)) {
                assertArrayEquals(file, m.toBytes());
                assertEquals(ModelKind.BCF, m.kind());
                assertEquals(List.of(100, 10, 5), List.of(m.numDraws(), m.numTrees(), m.numEffectTrees()));
                assertEquals(scores == null, m.estimatedPropensity());
                assertEquals(List.of("x1", "x2", "g"), m.trainingColumns().stream().map(TrainingColumn::name).toList());
                assertEquals(List.of("a", "b", "c"), m.trainingColumns().get(2).levels());
                Results got = m.bcfEffects(nine, nineScores, 0.95, TWO);
                for (String key : List.of("ate_draws", "cate_mean", "cate_draws", "cate_lower", "cate_upper", "mu_0", "mu_1")) {
                    assertArrayEquals(want.get(key), got.get(key), key);
                }
                assertArrayEquals(want.get("ate_draws_training"), m.summaryValues().get("ate_draws"));
                assertEquals(n, m.summaryValues().scalar("num_units"));
                assertEquals(Arrays.stream(z).sum(), m.summaryValues().scalar("num_treated"));
                sameText(name + (m == fitted ? ".fit" : ".loaded"), m.summary());
            }
            Results results = fitted.summaryValues(), fit = fitted.fitResults();
            for (String key : want.keySet()) {
                if (key.startsWith("causal.")) {
                    String bare = key.substring(7);
                    assertArrayEquals(want.get(key), (results.has(bare) ? results : fit).get(bare), key);
                }
            }
            assertArrayEquals(want.get("propensity"), fit.get("propensity"));
            List<AverageEffect> effects = fitted.tidy(0.95); // R's estimates, column by column
            assertArrayEquals(want.get("causal.estimates"), IntStream.range(0, 12).mapToDouble(i -> {
                AverageEffect e = effects.get(i % 3);
                return new double[] {e.estimate(), e.stdError(), e.confLow(), e.confHigh()}[i / 3];
            }).toArray());
            assertArrayEquals(want.get("causal.num_averaged"), effects.stream().mapToDouble(AverageEffect::n).toArray());
            Map<String, double[]> units = fitted.augment(z);
            assertArrayEquals(fit.get("cate_mean"), units.get("cate"));
            assertArrayEquals(IntStream.range(0, n).mapToDouble(i -> fit.get(z[i] == 1 ? "mu_1" : "mu_0")[i]).toArray(), units.get("fitted"));
            assertMessage("fitted in this program", () -> loaded.tidy(0.95));
            assertMessage("training rows", () -> loaded.augment(z));
            assertTrue(loaded.fitResults().names().isEmpty());
            if (scores != null) {
                assertMessage("propensity scores", () -> fitted.bcfEffects(nine, null, 0.95, TWO));
                assertMessage("1 propensity scores", () -> fitted.bcfEffects(nine, new double[1], 0.95, TWO));
            }
            DataTable extra = DataTable.builder().numbers("x1", new double[] {0.5}).numbers("x2", new double[] {0.5}).factor("g", List.of("a"))
                    .numbers("extra", new double[1]).build();
            double[] half = scores == null ? null : new double[] {0.5};
            assertTrue(StudiesTest.printed(() -> loaded.bcfEffects(extra, half, 0.95, TWO.withVerbose(true)))[1].contains("    extra"));
            assertArrayEquals(new String[] {"", ""}, StudiesTest.printed(() -> loaded.bcfEffects(extra, half, 0.95, TWO)));
        }
    }

    @Test
    void filesOfEveryKind(@TempDir Path directory) throws IOException {
        Path file = directory.resolve("model.bart");
        try (ExtendedModel model = (ExtendedModel) Bart.bartMachineLoad(FOLDER.resolve("mixed.bart"))) {
            model.bartMachineSave(file);
        }
        assertArrayEquals(Files.readAllBytes(FOLDER.resolve("mixed.bart")), Files.readAllBytes(file));
        try (BcfModel model = (BcfModel) Bart.bartMachineLoad(FOLDER.resolve("bcf_given.bart"))) {
            model.bartMachineSave(file);
        }
        try (SavedModel model = Bart.bartMachineLoad(file)) {
            assertEquals("bcf", model.kind().label());
        }
        byte[] bcf = Files.readAllBytes(FOLDER.resolve("bcf_given.bart")), mixed = Files.readAllBytes(FOLDER.resolve("mixed.bart"));
        assertThrows(IllegalArgumentException.class, () -> ExtendedModel.fromBytes(bcf));
        assertThrows(IllegalArgumentException.class, () -> BcfModel.fromBytes(mixed));
        assertThrows(IllegalArgumentException.class, () -> WrapperModel.fromBytes(bcf));
        assertThrows(IllegalArgumentException.class, () -> BartModel.fromBytes(mixed));
        assertThrows(IllegalArgumentException.class, () -> ExtendedModel.fromBytes(Arrays.copyOf(mixed, mixed.length - 1)));
        ExtendedModel closed = ExtendedModel.fromBytes(mixed);
        closed.close();
        closed.close();
        assertThrows(IllegalStateException.class, closed::summary);
        BcfModel closedToo = BcfModel.fromBytes(bcf);
        closedToo.close();
        assertThrows(IllegalStateException.class, closedToo::summaryValues);
    }

    @Test
    void refusalsAndStopping() {
        Response numeric = Response.numeric(y);
        assertMessage("none of the parts", () -> extended(ExtendedOptions.builder()));
        assertMessage("x9", () -> extended(ExtendedOptions.builder().linearCovariates("x9")));
        assertMessage("numbers", () -> extended(ExtendedOptions.builder().linearCovariates("g")));
        assertMessage("twice", () -> extended(ExtendedOptions.builder().linearCovariates("x1", "x1")));
        assertMessage("factor", () -> extended(ExtendedOptions.builder().randomIntercepts("x1")));
        assertMessage("below y", () -> extended(ExtendedOptions.builder().yUpper(Arrays.stream(y).map(v -> v - 1).toArray())));
        assertMessage("at least one predictor", () -> extended(ExtendedOptions.builder().linearCovariates("x1", "x2").randomIntercepts("g")));
        assertMessage("not both", () -> extended(ExtendedOptions.builder().yUpper(y).censored(censored())));
        assertMessage("1 values", () -> extended(ExtendedOptions.builder().yUpper(1)));
        assertMessage("1 values", () -> extended(ExtendedOptions.builder().censored(true)));
        String[] two = IntStream.range(0, n).mapToObj(i -> i % 2 == 0 ? "a" : "b").toArray(String[]::new);
        assertMessage("every level", () -> Bart.bartMachineOrdinal(all(), two, List.of("a", "b", "c"), OPTIONS, ExtendedOptions.defaults(), TWO));
        assertMessage("not one of the labels", () -> Bart.bartMachineOrdinal(all(), two, List.of("a", "c", "d"), OPTIONS, ExtendedOptions.defaults(), TWO));
        assertMessage("needs a regression",
                () -> Bart.bartMachineOrdinal(all(), two, List.of("a", "b", "c"), OPTIONS, ExtendedOptions.builder().censored(censored()).build(), TWO));
        ExtendedOptions noise = ExtendedOptions.builder().heteroskedastic(true).build();
        assertThrows(BartInterruptedException.class, () -> Bart.bartMachineExtended(all(), numeric, OPTIONS, noise, TWO.withProgress(share -> false)));
        double[] ones = new double[n];
        Arrays.fill(ones, 1);
        assertMessage("both values", () -> Bart.bartMachineBcf(all(), ones, y, BcfModel.defaultOptions(), BcfOptions.defaults(), TWO));
        assertMessage("2 propensity scores", () -> Bart.bartMachineBcf(all(), numbers("treatment"), y, BcfModel.defaultOptions(),
                BcfOptions.builder().propensityScores(0.5, 0.5).build(), TWO));
        assertThrows(BartInterruptedException.class, () -> Bart.bartMachineBcf(all(), numbers("treatment"), y, BcfModel.defaultOptions(), BcfOptions.defaults(),
                TWO.withProgress(share -> false)));
        assertArrayEquals(new String[] {"", ""}, StudiesTest.printed(() -> fit("mixed", TWO).close()));
    }

    private static void extended(ExtendedOptions.Builder e) {
        Bart.bartMachineExtended(all(), Response.numeric(y), OPTIONS, e.build(), TWO).close();
    }

    /** tidy() where flagged units are left out of the averages, against bindings/reference/checks/causal.txt */
    @Test
    void theTidyEffectsWithoutFlaggedUnitsAreRs() throws IOException {
        Map<String, double[]> want = NodesTest.numbersOf(Reference.DIRECTORY.resolve("checks/causal.txt"));
        double[] scores = Arrays.stream(numbers("x1")).map(v -> 0.3 + 0.4 * v).toArray();
        BcfOptions b = BcfOptions.builder().numEffectTrees(5).propensityScores(scores).overlapCut(0.1).excludeFlagged(true).build();
        BartOptions options = BcfModel.defaultOptions().toBuilder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(7).build();
        try (BcfModel model = Bart.bartMachineBcf(all(), numbers("treatment"), y, options, b, TWO)) {
            for (String name : List.of("forest", "forest_80")) {
                List<AverageEffect> t = model.tidy(name.equals("forest") ? 0.95 : 0.8);
                assertArrayEquals(want.get(name + ".estimate"), t.stream().mapToDouble(AverageEffect::estimate).toArray());
                assertArrayEquals(want.get(name + ".std.error"), t.stream().mapToDouble(AverageEffect::stdError).toArray());
                assertArrayEquals(want.get(name + ".conf.low"), t.stream().mapToDouble(AverageEffect::confLow).toArray());
                assertArrayEquals(want.get(name + ".conf.high"), t.stream().mapToDouble(AverageEffect::confHigh).toArray());
                assertArrayEquals(want.get(name + ".n"), t.stream().mapToDouble(AverageEffect::n).toArray());
            }
        }
    }

    @Test
    void theOtherSettingsReachTheEngine() throws IOException {
        BcfOptions changed = BcfOptions.builder().numEffectTrees(4).effectPrior(0.5, 2, 1).overlapRule(WrapperOptions.OverlapRule.CHISQ).overlapCut(0.5)
                .excludeFlagged(true).confLevel(0.5).build();
        BartOptions small = BcfModel.defaultOptions().toBuilder().numTrees(5).numBurnIn(20).numSamples(40).numChains(1).seed(1).build();
        try (BcfModel plain = Bart.bartMachineBcf(all(), numbers("treatment"), y, small, BcfOptions.builder().numEffectTrees(4).build(), TWO);
                BcfModel half = Bart.bartMachineBcf(all(), numbers("treatment"), y, small, BcfOptions.builder().numEffectTrees(4).confLevel(0.5).build(), TWO);
                BcfModel other = Bart.bartMachineBcf(all(), numbers("treatment"), y, small, changed, TWO)) {
            assertEquals(4, other.numEffectTrees());
            assertTrue(other.summaryValues().scalar("num_flagged") > 0); // the ATE is then without them, and so are its draws
            for (BcfModel m : List.of(plain, half, other)) {
                List<AverageEffect> t = m.tidy(m == plain ? 0.95 : 0.5);
                assertArrayEquals(m.summaryValues().get("estimates"), IntStream.range(0, 12).mapToDouble(i -> List.of(t.get(i % 3).estimate(), t.get(i % 3).stdError(),
                        t.get(i % 3).confLow(), t.get(i % 3).confHigh()).get(i / 3)).toArray());
            }
            BcfOptions given = BcfOptions.builder().propensityScores(new double[n]).build();
            for (BcfOptions b : List.of(BcfOptions.defaults(), given)) { // the propensity scores are estimated, or given; a stopped fit prints first too
                String[] printed = StudiesTest.printed(() -> assertThrows(BartInterruptedException.class, () ->
                        Bart.bartMachineBcf(all(), numbers("treatment"), y, small, b, TWO.withVerbose(true).withProgress(share -> false))));
                String text = String.join("\n", StudiesTest.textOf(Reference.DIRECTORY.resolve("checks/messages.txt"), "bcf")) + "\n";
                assertArrayEquals(new String[] {b == given ? "" : text, ""}, printed);
            }
            assertArrayEquals(new String[] {"", ""}, StudiesTest.printed(() ->
                    Bart.bartMachineBcf(all(), numbers("treatment"), y, small, BcfOptions.defaults(), TWO).close()));
            assertTrue(!Arrays.equals(plain.summaryValues().get("ate_draws"), other.summaryValues().get("ate_draws")));
            double[] a = plain.summaryValues().get("estimates"), b = half.summaryValues().get("estimates");
            assertArrayEquals(plain.summaryValues().get("ate_draws"), half.summaryValues().get("ate_draws"));
            assertTrue(b[9] - b[6] < a[9] - a[6]); // the 50% interval of the ATE is shorter
        }
    }

    private static void assertMessage(String part, Runnable action) {
        String message = assertThrows(IllegalArgumentException.class, action::run).getMessage();
        assertTrue(message.contains(part), message);
    }
}
