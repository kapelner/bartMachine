package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.stream.DoubleStream;
import java.util.stream.IntStream;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

/**
 * The checks of fitted models against bindings/reference/diagnostics (make_diagnostics_reference.R): every number and text of R's equal, NaN equal to NaN.
 * cpp_tests/test_model_checks.py makes the same calls of the C interface.
 */
class ModelChecksTest {
    private static final Path FOLDER = Reference.DIRECTORY.resolve("diagnostics");
    private static final RunOptions TWO = RunOptions.threads(2);
    private static final List<String> LEVELS = List.of("low", "mid", "high");
    /** The labels of the models of classes without an order: the package sorts them by their bytes, which gives R's order of the levels. */
    private static final List<String> SORTED = List.of("Low", "Mid", "high");
    private static final BartOptions OPTIONS = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(1).seed(11).build();
    private static final int[] FOLDS = IntStream.range(0, 80).map(i -> new int[] {7, 2, 9, 2}[i % 4]).toArray();
    private static final Map<String, double[]> WANT = new HashMap<>();
    private static final Map<String, List<String>> TEXTS = new HashMap<>();
    private static final Map<String, SavedModel> MODELS = new LinkedHashMap<>();
    private static Map<String, List<String>> columns;
    private static int n;
    private static DataTable data;
    private static DataTable incomplete;
    private static double[] missingX1;
    private static List<String> missingG;
    private static double[] y;
    private static double[] time;
    private static int[] event;
    private static double[] counts;
    private static double[] upper;
    private static String[] level;

    private static double[] column(String name) {
        return Reference.numbers(columns.get(name));
    }

    private static DataTable table(double[] x1, double[] x2, List<String> g) {
        return DataTable.builder().numbers("x1", x1).numbers("x2", x2).factor("g", g, List.of("a", "b", "c")).build();
    }

    private static double[] plusOne(double[] v) {
        return Arrays.stream(v).map(a -> 1 + a).toArray();
    }

    private static double[] reversed(double[] v) {
        return IntStream.range(0, v.length).mapToDouble(i -> v[v.length - 1 - i]).toArray();
    }

    private static int[] reversed(int[] v) {
        return IntStream.range(0, v.length).map(i -> v[v.length - 1 - i]).toArray();
    }

    private static String[] reversed(String[] v) {
        List<String> out = new ArrayList<>(List.of(v));
        Collections.reverse(out);
        return out.toArray(String[]::new);
    }

    private static double[] repeated(double value) {
        return DoubleStream.generate(() -> value).limit(n).toArray();
    }

    private static ExtendedOptions.Builder extended() {
        return ExtendedOptions.builder();
    }

    private static String[] sorted(String[] levels) {
        return Arrays.stream(levels).map(v -> SORTED.get(LEVELS.indexOf(v))).toArray(String[]::new);
    }

    private static MulticlassModel multiclass(MulticlassOptions.Builder options) {
        return Bart.bartMachineMulticlass(data, Response.classes(sorted(level)), OPTIONS, options.build(), TWO);
    }

    @BeforeAll
    static void fit() throws IOException {
        for (String part : List.of("calibration", "causal", "density", "extrapolation", "predictive", "regions", "survival")) {
            for (String file : List.of(part, "more_" + part)) {
                NodesTest.numbersOf(FOLDER.resolve(file + ".txt")).forEach((name, values) -> WANT.put(part + "/" + name, values));
            }
        }
        for (String file : List.of("texts", "more_texts", "printed")) {
            List<String> lines = null;
            for (String line : Files.readAllLines(FOLDER.resolve(file + ".txt"))) {
                if (line.startsWith("== ")) {
                    lines = new ArrayList<>();
                    TEXTS.put((file.equals("printed") ? "print/" : "") + line.substring(3), lines);
                } else {
                    lines.add(line);
                }
            }
        }
        columns = WrapperTest.csvOf(WrapperTest.DIRECTORY.resolve("data.csv"));
        y = column("y");
        n = y.length;
        time = column("time");
        event = Arrays.stream(column("event")).mapToInt(v -> (int) v).toArray();
        counts = Arrays.stream(column("y_hurdle")).map(v -> Math.rint(3 * v)).toArray();
        upper = IntStream.range(0, n).mapToDouble(i -> event[i] == 1 ? time[i] : Double.POSITIVE_INFINITY).toArray();
        level = Arrays.stream(y).mapToObj(v -> v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high").toArray(String[]::new);
        data = table(column("x1"), column("x2"), columns.get("g"));
        missingX1 = column("x1");
        missingG = new ArrayList<>(columns.get("g"));
        for (int i = 2; i < 73; i += 10) {
            missingX1[i] = Double.NaN;
        }
        for (int i = 4; i < 65; i += 20) {
            missingG.set(i, null);
        }
        incomplete = table(missingX1, column("x2"), missingG);
        Response numeric = Response.numeric(y);
        Response events = Response.classes(columns.get("event").toArray(String[]::new));
        BartOptions log = OPTIONS.toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build();
        MODELS.put("regression", Bart.bartMachine(data, numeric, OPTIONS, TWO));
        MODELS.put("class", Bart.bartMachine(data, events, OPTIONS, TWO));
        MODELS.put("incomplete", Bart.bartMachine(incomplete, numeric, OPTIONS.toBuilder().useMissingData(true).missingIndicators(true).build(), TWO));
        MODELS.put("settings", Bart.bartMachine(data, numeric,
                OPTIONS.toBuilder().varianceEstimate(BartOptions.VarianceEstimate.VARIANCE).numTrees(5).numChains(2).build(), TWO));
        MODELS.put("heteroskedastic", Bart.bartMachineExtended(data, numeric, OPTIONS, extended().heteroskedastic(true).numVarianceTrees(5).build(), TWO));
        MODELS.put("nonparametric", Bart.bartMachineExtended(data, numeric, OPTIONS.toBuilder().nonparametricErrors(true).build(), extended().build(), TWO));
        MODELS.put("log", Bart.bartMachineExtended(data, Response.numeric(time), log, extended().build(), TWO));
        MODELS.put("mixed", Bart.bartMachineExtended(data, numeric, OPTIONS, extended().linearCovariates("x2").randomIntercepts("g").build(), TWO));
        MODELS.put("censored", Bart.bartMachineExtended(data, Response.numeric(time), OPTIONS, extended().yUpper(upper).build(), TWO));
        MODELS.put("quantile", Bart.bartMachineExtended(data, numeric, OPTIONS.toBuilder().quantile(0.3).build(), extended().build(), TWO));
        MODELS.put("class_parts", Bart.bartMachineExtended(data, events, OPTIONS, extended().linearCovariates("x2").randomIntercepts("g").build(), TWO));
        MODELS.put("log_parts", Bart.bartMachineExtended(data, Response.numeric(time), log,
                extended().linearCovariates("x2").heteroskedastic(true).numVarianceTrees(5).build(), TWO));
        MODELS.put("ordinal", Bart.bartMachineOrdinal(data, level, LEVELS, OPTIONS, extended().build(), TWO));
        MODELS.put("ordinal_parts", Bart.bartMachineOrdinal(data, level, LEVELS, OPTIONS, extended().linearCovariates("x2").build(), TWO));
        MODELS.put("poisson", Bart.bartMachineCount(data, counts, OPTIONS, WrapperOptions.defaults(), TWO));
        MODELS.put("negative_binomial", Bart.bartMachineCount(data, counts, OPTIONS,
                WrapperOptions.builder().family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).exposure(plusOne(column("x1"))).build(), TWO));
        MODELS.put("hurdle", Bart.bartMachineHurdle(data, column("y_hurdle"), OPTIONS, WrapperOptions.defaults(), TWO));
        MODELS.put("discrete", Bart.bartMachineSurvival(data, time, event, OPTIONS, WrapperOptions.defaults(), TWO));
        MODELS.put("effect", causal(y, WrapperOptions.builder()));
    }

    private static WrapperModel causal(double[] response, WrapperOptions.Builder options) {
        return Bart.bartMachineCausal(data, column("treatment"), response, OPTIONS, options.build(), TWO);
    }

    @AfterAll
    static void close() {
        MODELS.values().forEach(SavedModel::close);
        MODELS.clear();
        WANT.clear();
        TEXTS.clear();
    }

    private static CheckOptions.Builder seeded() {
        return CheckOptions.builder().seed(3).plot(false);
    }

    private static void same(String name, double... values) {
        assertTrue(WANT.containsKey(name), name);
        assertArrayEquals(WANT.get(name), values, name);
    }

    private static double[] doubles(int[] values) {
        return Arrays.stream(values).asDoubleStream().toArray();
    }

    /** Pairs of the name in the reference file and the column. */
    private static void sameColumns(String name, CheckTable table, String... pairs) {
        for (int i = 0; i < pairs.length; i += 2) {
            same(name + "." + pairs[i], table.numbers(pairs[i + 1]));
        }
    }

    private static void samePrint(String name, String text) {
        assertEquals(TEXTS.get("print/" + name), List.of(text.replaceFirst("\n$", "").split("\n", -1)), name);
    }

    /** The checks of new data that R's reference has: the training rows, with the responses in reverse. */
    private static CheckOptions.Builder newData(CheckOptions.Builder o, String model) {
        o.newData(model.equals("incomplete") ? incomplete : data);
        switch (model) {
            case "class", "class_parts" -> o.newY(reversed(columns.get("event").toArray(String[]::new)));
            case "ordinal" -> o.newY(reversed(level));
            case "multiclass" -> o.newY(sorted(reversed(level)));
            case "poisson", "negative_binomial" -> o.newY(reversed(counts)).newExposure(plusOne(column("x2")));
            case "hurdle" -> o.newY(reversed(column("y_hurdle")));
            case "log", "log_parts" -> o.newY(reversed(time));
            case "censored" -> o.newY(reversed(time)).newYUpper(reversed(upper));
            default -> o.newY(reversed(y));
        }
        return o;
    }

    private static void sameCalibration(String name, ModelCheck c) {
        String at = "calibration/" + name;
        assertEquals("check_calibration", c.check());
        sameColumns(at, c.table(), "statistic", "statistic", "df", "df", "p_value", "p_value");
        assertTrue(Arrays.stream(c.table().numbers("n")).allMatch(v -> v == n));
        if (WANT.containsKey(at + ".folds")) {
            same(at + ".folds", doubles(c.folds()));
        } else {
            assertNull(c.folds());
        }
        if (c.pit() != null) {
            assertEquals(List.of("table", "histogram", "coverage", "coverage_by_prediction"), c.tableNames());
            assertEquals(List.of("location", "spread", "skewness", "omnibus", "coverage"), c.table().texts("test"));
            same(at + ".pit", c.pit());
            sameColumns(at, c.histogram(), "density", "density");
            int bins = c.histogram().rows();
            for (int b = 0; b < bins; b++) {
                assertEquals((double) b / bins, c.histogram().numbers("from")[b]);
                assertEquals((b + 1.0) / bins, c.histogram().numbers("to")[b]);
            }
            for (String end : List.of("lower", "upper")) {
                double[] v = c.histogram().numbers(end);
                same(at + ".density_" + end, v[0]);
                assertEquals(1, Arrays.stream(v).distinct().count());
            }
            for (String column : List.of("from", "to", "n", "coverage", "lower", "upper")) {
                same(at + ".group_" + column, c.coverageByPrediction().numbers(column));
            }
            for (String[] pair : new String[][] {{"coverage", "coverage"}, {"coverage_lower", "lower"}, {"coverage_upper", "upper"}}) {
                double[] v = c.coverage().numbers(pair[1]);
                same(at + "." + pair[0], IntStream.of(9, 24, 49, 74, 89, 94, 98).mapToDouble(i -> v[i]).toArray());
            }
            assertEquals(99, c.coverage().rows());
            assertNull(c.bins());
            return;
        }
        assertEquals(name.startsWith("class") ? List.of("1", "0") : name.startsWith("ordinal") ? LEVELS : SORTED, c.levels());
        assertEquals(2 * c.calibrationError().length, c.table().texts("level").size());
        same(at + ".bin_level", c.bins().texts("level").stream().mapToDouble(c.levels()::indexOf).toArray());
        sameColumns(at, c.bins(), "predicted", "predicted", "observed", "observed", "lower", "lower", "upper", "upper", "bin_n", "n");
        same(at + ".calibration_error", c.calibrationError());
        same(at + ".p_hat", c.pHat().toArray());
        assertEquals(n, c.pHat().rows());
        assertNull(c.coverage());
    }

    private static void sameDensity(String name, ModelCheck c) {
        sameColumns("density/" + name, c.table(), "log_density", "log_density", "se", "se", "mean", "mean");
        same("density/" + name + ".pointwise", c.pointwise());
    }

    @Test
    void calibrationAndDensityAreRs() {
        Set<String> names = new TreeSet<>();
        for (String name : WANT.keySet()) {
            if (name.startsWith("density/") && name.endsWith(".pointwise")) {
                names.add(name.substring("density/".length(), name.length() - ".pointwise".length()));
            }
        }
        names.remove("soft"); // no language has soft splits
        names.remove("settings");
        assertTrue(names.size() >= 15, names.toString());
        for (String name : names) {
            boolean ofNew = name.endsWith("_new");
            String base = ofNew ? name.substring(0, name.length() - 4) : name;
            Map<String, MulticlassOptions.Method> methods = Map.of("multiclass", MulticlassOptions.Method.PROBIT_INDEPENDENT,
                    "sequential", MulticlassOptions.Method.SEQUENTIAL, "probit", MulticlassOptions.Method.PROBIT, "logit", MulticlassOptions.Method.LOGIT);
            SavedModel model = MODELS.get(base);
            if (model == null) {
                MulticlassOptions.Builder o = MulticlassOptions.builder().multiclassMethod(methods.get(base));
                model = multiclass(base.equals("probit") ? o.numMc(50) : o);
                MODELS.put(base, model);
            }
            DataTable training = ofNew ? null : base.equals("incomplete") ? incomplete : data; // new data need no training data
            CheckOptions o = ofNew ? newData(CheckOptions.builder().seed(3), base).build() : CheckOptions.builder().seed(3).kFolds(3).build();
            CheckOptions.Builder bins = CheckOptions.builder().seed(3).plot(false).numBins(5);
            CheckOptions calibration = (ofNew ? newData(bins, base) : bins.kFolds(3)).build();
            try (ModelCheck c = model.checkCalibration(training, calibration, TWO); ModelCheck d = model.logPredictiveDensity(training, o, TWO)) {
                sameCalibration(name, c);
                sameDensity(name, d);
                assertNull(d.figure());
                if (TEXTS.containsKey("print/calibration." + name)) {
                    samePrint("calibration." + name, c.toString().replace("Low", "low").replace("Mid", "mid"));
                }
                if (TEXTS.containsKey("print/density." + name)) {
                    samePrint("density." + name, d.toString());
                }
            }
        }
        CheckOptions leaveOneOut = CheckOptions.builder().seed(3).kFolds(Double.POSITIVE_INFINITY).build();
        sameDensity("settings", MODELS.get("settings").logPredictiveDensity(data, leaveOneOut, TWO));
        sameCalibration("given_folds", MODELS.get("regression").checkCalibration(data, seeded().numBins(5).foldsVec(FOLDS).build(), TWO));
        sameCalibration("given_groups", MODELS.get("regression").checkCalibration(data, seeded().kFolds(3).numBins(5).numGroups(3).coverageLevel(0.8).build(), TWO));
    }

    private static void samePredictive(String name, ModelCheck c) {
        sameColumns("predictive/" + name, c.table(), "observed", "observed", "mean", "mean", "lower", "lower", "upper", "upper", "p_value", "p_value");
        same("predictive/" + name + ".replicated", c.replicated().toArray());
    }

    @Test
    void thePosteriorPredictiveChecksAreRs() {
        String[] all = {"mean", "variance", "skewness", "min", "max", "share_zeros"};
        for (String name : List.of("regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle")) {
            for (String how : List.of("in_sample", "out_of_fold")) {
                ModelCheck c = MODELS.get(name).checkPosteriorPredictive(data, seeded().statistics(all).predictions(how).kFolds(3).numDraws(40).build(), TWO);
                samePredictive(name + (how.equals("in_sample") ? "" : "_folds"), c);
                assertEquals(List.of(all), c.table().texts("statistic"));
                assertEquals(40, c.table().numbers("num_draws")[5]);
            }
        }
        ModelCheck parts = MODELS.get("log_parts").checkPosteriorPredictive(data, seeded().build(), TWO);
        samePredictive("log_parts", parts);
        assertEquals(TEXTS.get("predictive.log_parts"), parts.table().texts("statistic"));
        ModelCheck defaults = MODELS.get("poisson").checkPosteriorPredictive(data, seeded().build(), TWO);
        samePredictive("poisson_default", defaults);
        assertEquals(TEXTS.get("predictive.poisson_default"), defaults.table().texts("statistic"));
        samePrint("predictive.poisson_default", defaults.toString());
    }

    @Test
    void yourOwnStatistics() {
        CheckOptions.Builder o = seeded().numDraws(40).confLevel(0.8).statistic("above", v -> Arrays.stream(v).filter(a -> a > 2).count() / (double) v.length).statistics("max")
                .statistic(null, v -> {
                    double sum = 0;
                    for (int i = 0; i < v.length; i++) {
                        sum += v[i] * v[i];
                        v[i] = -1; // the array is the function's own
                    }
                    return sum;
                }).statistic("max", "min").statistics("max");
        ModelCheck c = MODELS.get("poisson").checkPosteriorPredictive(data, o.build(), TWO);
        samePredictive("functions", c);
        assertEquals(TEXTS.get("predictive.functions"), c.table().texts("statistic"));
        samePrint("predictive.functions", c.toString());
        refused("not defined for the data or for a simulated set: above.",
                () -> MODELS.get("poisson").checkPosteriorPredictive(data, seeded().statistic("above", v -> Double.NaN).build(), TWO));
        IllegalStateException own = new IllegalStateException("mine");
        assertEquals(own, assertThrows(IllegalStateException.class, () -> MODELS.get("poisson").checkPosteriorPredictive(data, seeded().statistic("above", v -> {
            throw own;
        }).build(), TWO)));
    }

    private static void sameSurvival(String name, ModelCheck c) {
        String at = "survival/" + name;
        sameColumns(at, c.summary(), "estimate", "estimate", "lower", "lower", "upper", "upper");
        sameColumns(at, c.riskGroups(), "n", "n", "observed", "observed", "expected", "expected", "statistic", "statistic", "p_value", "p_value");
        sameColumns(at, c.brier(), "time", "time", "brier", "brier", "brier_km", "brier_km", "scaled_brier", "scaled_brier");
        sameColumns(at, c.curves(), "predicted", "predicted", "km", "observed", "km_lower", "lower", "km_upper", "upper", "at_risk", "at_risk");
        assertEquals(n, c.survival().rows());
        assertEquals(c.brier().rows(), c.survival().columns());
        for (int digits : new int[] {0, 5}) {
            String key = "survival." + name + (digits == 5 ? ".digits5" : "");
            if (TEXTS.containsKey("print/" + key)) {
                samePrint(key, c.text(digits));
            }
        }
    }

    @Test
    void theSurvivalChecksAreRs() {
        SavedModel discrete = MODELS.get("discrete");
        double[] logTime = WANT.get("survival/aft.response"); // log() of another platform can differ by a last bit
        double[] logUpper = IntStream.range(0, n).mapToDouble(i -> event[i] == 1 ? logTime[i] : Double.POSITIVE_INFINITY).toArray();
        try (WrapperModel grid = Bart.bartMachineSurvival(data, time, event, OPTIONS, WrapperOptions.builder().numTimePoints(8).build(), TWO);
                ExtendedModel aft = Bart.bartMachineExtended(data, Response.numeric(logTime), OPTIONS, extended().yUpper(logUpper).build(), TWO)) {
            sameSurvival("discrete", discrete.checkSurvivalPredictions(data, seeded().kFolds(3).build(), TWO));
            ModelCheck c = grid.checkSurvivalPredictions(data, seeded().kFolds(3).times(0.5, 1, 2).build(), TWO);
            sameSurvival("grid", c);
            same("survival/grid.survival", c.survival().toArray());
            sameSurvival("aft", aft.checkSurvivalPredictions(data, seeded().kFolds(3).build(), TWO));
            sameSurvival("aft_new", aft.checkSurvivalPredictions(null, newSurvival().build(), TWO));
        }
        sameSurvival("new", discrete.checkSurvivalPredictions(null, newSurvival().numGroups(2).build(), TWO));
        SavedModel ofTime = MODELS.get("censored");
        sameSurvival("time", ofTime.checkSurvivalPredictions(data, seeded().kFolds(3).logScale(false).build(), TWO));
        sameSurvival("time_new", ofTime.checkSurvivalPredictions(null, newSurvival().logScale(false).times(0.5, 1).numGroups(1).build(), TWO));
        sameSurvival("settings", discrete.checkSurvivalPredictions(data, seeded().confLevel(0.8).numGroups(5).foldsVec(FOLDS).build(), TWO));

        refused("Give new_data, new_time and new_event together.", () -> discrete.checkSurvivalPredictions(data, seeded().newTime(repeated(1)).build(), TWO));
        refused("There are no events, so there is nothing to compare",
                () -> discrete.checkSurvivalPredictions(null, newSurvival().newEvent(new int[n]).build(), TWO));
        refused("new_event must be 1 (or TRUE) for an event",
                () -> discrete.checkSurvivalPredictions(null, newSurvival().newEvent(IntStream.range(0, n).map(i -> 2).toArray()).build(), TWO));
        refused("needs a model of bart_machine_survival()", () -> MODELS.get("regression").checkSurvivalPredictions(data));
        refused("check_calibration() does not support survival models: see check_survival_predictions().", () -> discrete.checkCalibration(data));
    }

    private static CheckOptions.Builder newSurvival() {
        return seeded().newData(data).newTime(reversed(time)).newEvent(reversed(event));
    }

    private static void sameCausal(String name, ModelCheck c) {
        Map<String, CheckTable> tables = Map.of("overlap", c.overlap(), "balance", c.balance(), "sensitivity", c.sensitivity(), "benchmarks", c.benchmarks());
        String at = "causal/" + name + ".";
        List<String> keys = WANT.keySet().stream().filter(key -> key.startsWith(at)).toList();
        assertEquals(25, keys.size());
        for (String key : keys) {
            String[] what = key.substring(at.length()).split("\\.");
            same(key, what[0].equals("propensity") ? c.propensity() : what[0].equals("weights") ? c.weights() : tables.get(what[0]).numbers(what[1]));
        }
        assertTrue(!c.title().isEmpty());
        for (int digits : new int[] {0, 5}) {
            String key = "causal." + name + (digits == 5 ? ".digits5" : "");
            if (TEXTS.containsKey("print/" + key)) {
                samePrint(key, c.text(digits));
            }
        }
    }

    @Test
    void theCausalChecksAreRs() {
        SavedModel effect = MODELS.get("effect");
        double[] given = Arrays.stream(column("x1")).map(v -> 0.3 + 0.4 * v).toArray();
        CheckOptions folds = seeded().kFolds(3).build();
        sameCausal("folds", effect.checkCausalAssumptions(data, folds, TWO));
        sameCausal("model", effect.checkCausalAssumptions(data, seeded().propensity("model").estimand("ATT").build(), TWO));
        sameCausal("given", effect.checkCausalAssumptions(data, seeded().propensity(given).estimand("ATC").build(), TWO));
        BartOptions ofBcf = BcfModel.defaultOptions().toBuilder().numTrees(10).numBurnIn(50).numSamples(100).numChains(1).seed(11).build();
        try (WrapperModel binary = causal(column("event"), WrapperOptions.builder().binary(true));
                WrapperModel scores = causal(y, WrapperOptions.builder().propensityScores(given));
                WrapperModel none = causal(y, WrapperOptions.builder().propensity(WrapperOptions.Propensity.NONE).confLevel(0.9));
                BcfModel bcf = Bart.bartMachineBcf(data, column("treatment"), y, ofBcf, BcfOptions.builder().numEffectTrees(5).build(), TWO)) {
            sameCausal("binary", binary.checkCausalAssumptions(data, folds, TWO));
            sameCausal("scores", scores.checkCausalAssumptions(data, folds, TWO));
            sameCausal("none", none.checkCausalAssumptions(data, folds, TWO));
            sameCausal("bcf", bcf.checkCausalAssumptions(data, folds, TWO));
            refused("propensity = FALSE", () -> none.checkCausalAssumptions(data, seeded().propensity("model").build(), TWO));
            refused("this object has the class \"bartMachineBCF\"", () -> bcf.checkCalibration(data));
        }
        refused("above 0 and below 1", () -> effect.checkCausalAssumptions(data, seeded().propensity(new double[n]).build(), TWO));
        refused("a score, not missing, for each of the 80 training rows", () -> effect.checkCausalAssumptions(data, seeded().propensity(0.5).build(), TWO));
        refused("this object has the class \"bartMachineCount\"", () -> MODELS.get("poisson").checkCausalAssumptions(data));
        refused("estimand must be \"ATE\" or \"ATT\" or \"ATC\", not \"ate\"", () -> CheckOptions.builder().estimand("ate"));
        refused("propensity must be \"model\"", () -> CheckOptions.builder().propensity("none"));
    }

    private static CheckOptions.Builder regionOptions() {
        return seeded().numSignFlips(39).kFolds(3);
    }

    private static void sameRegions(String name, ModelCheck c) {
        String at = "regions/" + name;
        for (String column : List.of("n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse")) {
            sameColumns(at, c.table(), column, column);
        }
        same(at + ".errors", c.errors());
        same(at + ".region_of_record", doubles(c.regionOfRecord()));
        assertEquals(TEXTS.get("regions." + name), c.table().texts("region"));
        if (TEXTS.containsKey("print/regions." + name)) {
            samePrint("regions." + name, c.toString());
        }
    }

    @Test
    void theErrorRegionsAreRs() {
        for (String name : List.of("regression", "class", "poisson", "hurdle", "mixed", "incomplete")) {
            sameRegions(name, MODELS.get(name).checkSystematicErrorRegions(name.equals("incomplete") ? incomplete : data, regionOptions().build(), TWO));
        }
        SavedModel regression = MODELS.get("regression");
        sameRegions("deep", regression.checkSystematicErrorRegions(data, regionOptions().newData(data).newY(reversed(y)).maxDepth(3).minSize(5).build(), TWO));
        DataTable elsewhere = DataTable.builder().numbers("time", time).numbers("end_time", column("end_time")).build();
        sameRegions("elsewhere", regression.checkSystematicErrorRegions(data, regionOptions().searchIn(elsewhere).build(), TWO));
        for (String name : List.of("negative_binomial", "hurdle", "class")) {
            sameRegions(name + "_new", MODELS.get(name).checkSystematicErrorRegions(null, newData(regionOptions(), name).build(), TWO));
        }
        sameRegions("censored_new",
                MODELS.get("censored").checkSystematicErrorRegions(null, regionOptions().newData(data).newY(reversed(time)).build(), TWO));
        refused("binary classification models, not for ordinal ones, which have an error per level.", () -> MODELS.get("ordinal").checkSystematicErrorRegions(data));
        refused("does not support censored responses, whose errors are not known", () -> MODELS.get("censored").checkSystematicErrorRegions(data));
        DataTable small = DataTable.builder().numbers("a", new double[] {1, 1, 1, 1, 1}).build();
        refused("search_in must have a row for each of the 80 records; it has 5.",
                () -> regression.checkSystematicErrorRegions(data, seeded().searchIn(small).build(), TWO));
    }

    @Test
    void theExtrapolationsAreRs() {
        double[] x2 = {0.5, 0.5, 9.0, -9.0, 0.1};
        DataTable far = table(new double[] {-1.0, 0.2, 0.5, 3.0, 0.7}, x2, columns.get("g").subList(0, 5));
        DataTable first = table(Arrays.copyOf(missingX1, 5), Arrays.copyOf(column("x2"), 5), missingG.subList(0, 5));
        if (!MODELS.containsKey("multiclass")) {
            MODELS.put("multiclass", multiclass(MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.PROBIT_INDEPENDENT)));
        }
        for (String name : List.of("regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete")) {
            boolean missing = name.equals("incomplete");
            ModelCheck c = MODELS.get(name).checkExtrapolation(missing ? incomplete : data, missing ? first : far, false, TWO);
            String at = "extrapolation/" + name;
            sameColumns(at, c.table(), "dissimilarity", "dissimilarity", "flagged", "flagged");
            same(at + ".nearest", plusOne(c.table().numbers("nearest"))); // from 0 here, from 1 in R
            same(at + ".threshold", c.threshold());
            same(at + ".training", c.training());
            same(at + ".weights", c.weights());
            assertEquals(c.weights().length, c.features().size());
            assertEquals(TEXTS.get("extrapolation." + name), c.table().texts("outside"));
            double[] flagged = c.table().numbers("flagged");
            Boolean[] truths = c.table().truths("flagged");
            for (int i = 0; i < 5; i++) {
                assertEquals(Double.isNaN(flagged[i]) ? null : (Boolean) (flagged[i] == 1), truths[i]);
            }
            if (TEXTS.containsKey("print/extrapolation." + name)) {
                samePrint("extrapolation." + name, c.toString());
            }
        }
        refused("for models of bartMachine()", () -> MODELS.get("poisson").checkExtrapolation(data, data));
        refused("new_data", () -> MODELS.get("regression").checkExtrapolation(data, null));
    }

    private static void refused(String words, Executable call) {
        String message = assertThrows(IllegalArgumentException.class, call).getMessage();
        assertTrue(message.contains(words), message);
    }

    @Test
    void aLoadedModelChecksNewDataOnly() throws IOException {
        String main = "needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model.";
        String other = "needs the training data, which a model loaded from a file does not have: rebuild the model.";
        for (String name : List.of("regression", "mixed", "class", "ordinal", "poisson", "hurdle")) {
            try (SavedModel loaded = Bart.fromBytes(MODELS.get(name).toBytes())) {
                refused("check_calibration() " + (loaded instanceof WrapperModel ? other : main), () -> loaded.checkCalibration(data));
                if (WANT.containsKey("calibration/" + name + "_new.statistic")) {
                    sameCalibration(name + "_new", loaded.checkCalibration(null, newData(seeded().numBins(5), name).build(), TWO));
                }
            }
        }
        try (SavedModel discrete = Bart.fromBytes(MODELS.get("discrete").toBytes()); SavedModel effect = Bart.fromBytes(MODELS.get("effect").toBytes());
                SavedModel poisson = Bart.fromBytes(MODELS.get("poisson").toBytes()); SavedModel regression = Bart.fromBytes(MODELS.get("regression").toBytes());
                SavedModel hurdle = Bart.fromBytes(MODELS.get("hurdle").toBytes())) {
            refused("check_survival_predictions() " + other, () -> discrete.checkSurvivalPredictions(data));
            sameSurvival("new", discrete.checkSurvivalPredictions(null, newSurvival().numGroups(2).build(), TWO));
            refused("check_causal_assumptions() " + other, () -> effect.checkCausalAssumptions(data));
            refused(other, () -> poisson.checkPosteriorPredictive(data));
            refused("check_extrapolation() " + main, () -> regression.checkExtrapolation(data, data));
            sameRegions("hurdle_new", hurdle.checkSystematicErrorRegions(null, newData(regionOptions(), "hurdle").build(), TWO));
        }
    }

    private static void refusedCalibration(String words, String model, CheckOptions.Builder options) {
        refused(words, () -> MODELS.get(model).checkCalibration(data, options.build(), TWO));
    }

    @Test
    void theRefusalsAreRs() {
        refused("give the table the model was fitted to", () -> MODELS.get("regression").checkCalibration(null));
        double[] back = reversed(y);
        refusedCalibration("Give new_data and new_y together.", "regression", seeded().newY(back));
        refusedCalibration("new_y must have a value, not missing, for each row of new_data.", "regression", seeded().newData(data).newY(1, 2, 3, 4, 5));
        refusedCalibration("new_exposure is for count models.", "regression", seeded().newData(data).newY(back).newExposure(1));
        refusedCalibration("new_data has rows with missing values", "regression", seeded().newData(incomplete).newY(back));
        refusedCalibration("new_y must be positive: the model is one of log(y).", "log", seeded().newData(data).newY(new double[n]));
        refusedCalibration("new_y must have whole numbers: the model is of counts.", "poisson", seeded().newData(data).newY(repeated(0.5)));
        refusedCalibration("check_calibration() does not support quantile models (this one was built with quantile = 0.3): it models one quantile", "quantile", seeded());
        refusedCalibration("k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out).", "regression", seeded().kFolds(81));
        refusedCalibration("k_folds must be at least 2", "regression", seeded().kFolds(Double.NaN));
        refusedCalibration("folds_vec must have at least two folds.", "regression", seeded().foldsVec(new int[n]));
        refusedCalibration("folds_vec must have the fold of each of the 80 training rows", "regression", seeded().foldsVec(1, 2));
        refusedCalibration("conf_level", "regression", seeded().confLevel(1));
        refusedCalibration("num_bins", "regression", seeded().numBins(1));
        refused("for the probabilities of a classification model see check_calibration().", () -> MODELS.get("class").checkPosteriorPredictive(data));
        refused("check_posterior_predictive() does not support censored responses", () -> MODELS.get("censored").checkPosteriorPredictive(data));
        refused("statistics must have names of statistics (mean, variance, skewness, min, max, share_zeros)",
                () -> MODELS.get("regression").checkPosteriorPredictive(data, seeded().statistics("median").build(), TWO));
        // the package's own
        String[] unknown = level.clone();
        unknown[3] = "highest";
        refusedCalibration("new_y has levels the model was not trained on: highest.", "ordinal", seeded().newData(data).newY(unknown));
        refusedCalibration("an array of labels", "class", seeded().newData(data).newY(back));
        refusedCalibration("an array of numbers", "regression", seeded().newData(data).newY(unknown));
        refusedCalibration("checkCalibration() has no num_draws", "regression", seeded().numDraws(2));
        refusedCalibration("checkCalibration() has no predictions", "regression", seeded().predictions("in_sample"));
        refused("predictions must be \"in_sample\" or \"out_of_fold\"", () -> CheckOptions.builder().predictions("folds"));
    }

    @Test
    void aCheckCanBeStopped() {
        for (String name : List.of("regression", "mixed", "ordinal", "poisson", "hurdle")) {
            assertThrows(BartInterruptedException.class,
                    () -> MODELS.get(name).checkCalibration(data, CheckOptions.defaults(), RunOptions.threads(1).withProgress(share -> false)), name);
        }
        Thread.currentThread().interrupt();
        try {
            assertThrows(BartInterruptedException.class, () -> MODELS.get("effect").checkCausalAssumptions(data));
        } finally {
            Thread.interrupted();
        }
        List<Double> shares = new ArrayList<>();
        MODELS.get("regression").logPredictiveDensity(data, CheckOptions.defaults(), TWO.withProgress(shares::add)).close();
        assertTrue(!shares.isEmpty() && shares.stream().allMatch(s -> 0 <= s && s <= 1));
    }

    @Test
    void theThreadsDoNotChangeTheResult() {
        CheckOptions o = seeded().kFolds(3).build();
        ModelCheck one = MODELS.get("mixed").checkCalibration(data, o, RunOptions.threads(1));
        ModelCheck two = MODELS.get("mixed").checkCalibration(data, o, TWO);
        assertArrayEquals(one.pit(), two.pit());
        assertEquals(one.text(15), two.text(15));
    }

    @Test
    void theFigures() throws IOException {
        CheckOptions folds = CheckOptions.builder().kFolds(3).seed(3).build();
        try (ModelCheck c = MODELS.get("ordinal").checkCalibration(data, folds, TWO)) {
            assertEquals(Map.of(), c.figures());
            List<Figure> again = c.plot();
            assertEquals(1, again.size());
            assertEquals(again.get(0).json(), c.figure().json());
            again.get(0).close();
            PlotsTest.check(c.figure(), "\"layers\"");
        }
        for (ModelCheck c : List.of(MODELS.get("poisson").checkPosteriorPredictive(data), MODELS.get("mixed").checkSystematicErrorRegions(data, folds, TWO),
                MODELS.get("mixed").checkExtrapolation(data, data))) {
            PlotsTest.check(c.figure(), "\"layers\"");
        }
        ModelCheck survival = MODELS.get("discrete").checkSurvivalPredictions(data, folds, TWO);
        assertNull(survival.figure());
        assertEquals(List.of("brier", "risk_groups"), List.copyOf(survival.figures().keySet()));
        ModelCheck causal = MODELS.get("effect").checkCausalAssumptions(data, CheckOptions.builder().propensity("model").build(), TWO);
        assertEquals(List.of("overlap", "balance", "sensitivity"), List.copyOf(causal.figures().keySet()));
        Set<String> described = new HashSet<>();
        for (Figure figure : List.of(survival.figures().get("brier"), survival.figures().get("risk_groups"), causal.figures().get("overlap"),
                causal.figures().get("balance"), causal.figures().get("sensitivity"))) {
            described.add(figure.json());
            PlotsTest.check(figure, "\"layers\"");
        }
        assertEquals(5, described.size());
        ModelCheck without = MODELS.get("effect").checkCausalAssumptions(data, CheckOptions.builder().propensity("model").plot(false).build(), TWO);
        assertEquals(Map.of(), without.figures());
        assertEquals(3, without.plot().size());
        without.close();
        without.close();
        assertThrows(IllegalStateException.class, without::plot);
        assertThrows(IllegalStateException.class, () -> without.text(0));
        assertEquals("ModelCheck[check_causal_assumptions, closed]", without.toString());
        assertEquals(n, without.propensity().length);
        refused("the table has no column \"x\"", () -> without.overlap().numbers("x"));
        refused("has texts", () -> without.overlap().numbers("arm"));
        refused("has numbers", () -> without.overlap().texts("n"));
    }
}
