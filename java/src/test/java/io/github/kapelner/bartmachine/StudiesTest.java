package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Messages, cross-validation, the search for the settings, counts of trees, split probabilities and the multiclass diagnostics against
 * bindings/reference/studies (make_studies_reference.R), as cpp_tests/test_studies.py checks through the C interface.
 */
class StudiesTest {
    private static final Path DIRECTORY = Reference.DIRECTORY.resolve("studies");
    private static final RunOptions RUN = RunOptions.threads(2);

    /** The numbers of one file, and which of them were compared. */
    private static final class Expected {
        final Map<String, double[]> numbers;
        final Set<String> left;

        Expected(String kind) throws IOException {
            numbers = NodesTest.numbersOf(DIRECTORY.resolve(kind + ".txt"));
            left = new HashSet<>(numbers.keySet());
        }

        void same(String name, double[] values) {
            assertTrue(numbers.containsKey(name), name);
            assertArrayEquals(numbers.get(name), values, name);
            left.remove(name);
        }

        /** Every number whose name starts with the prefix. */
        void all(String prefix, Function<String, double[]> values) {
            List<String> names = numbers.keySet().stream().filter(n -> n.startsWith(prefix)).toList();
            assertTrue(!names.isEmpty(), prefix);
            names.forEach(n -> same(n, values.apply(n.substring(prefix.length()))));
        }
    }

    private static List<String> textOf(String name) {
        return textOf(DIRECTORY.resolve("messages.txt"), name);
    }

    /** The lines after "== name" of a file of texts. */
    static List<String> textOf(Path file, String name) {
        try {
            List<String> out = new ArrayList<>();
            boolean inside = false;
            for (String line : Files.readAllLines(file)) {
                if (line.startsWith("== ")) {
                    inside = line.equals("== " + name);
                } else if (inside) {
                    out.add(line);
                }
            }
            assertTrue(!out.isEmpty(), name);
            return out;
        } catch (IOException e) {
            throw new java.io.UncheckedIOException(e);
        }
    }

    private static void sameText(String name, String text) {
        assertEquals(textOf(name), Arrays.asList(text.replaceAll("\n+$", "").split("\n", -1)), name);
    }

    /** What the action prints to the standard output and to the standard error, with \n at the end of every line (println ends them with \r\n on Windows). */
    static String[] printed(Runnable action) {
        PrintStream out = System.out, err = System.err;
        ByteArrayOutputStream toOut = new ByteArrayOutputStream(), toErr = new ByteArrayOutputStream();
        System.setOut(new PrintStream(toOut, true, StandardCharsets.UTF_8));
        System.setErr(new PrintStream(toErr, true, StandardCharsets.UTF_8));
        try {
            action.run();
        } finally {
            System.setOut(out);
            System.setErr(err);
        }
        String end = System.lineSeparator();
        return new String[] {toOut.toString(StandardCharsets.UTF_8).replace(end, "\n"), toErr.toString(StandardCharsets.UTF_8).replace(end, "\n")};
    }

    private static double[] fromOne(int[] zeroBased) {
        return Arrays.stream(zeroBased).mapToDouble(v -> v + 1).toArray();
    }

    private static DataTable rows(Reference r, int n) {
        return DataTable.builder().numbers("x1", Arrays.copyOf(r.numbersOf("x1"), n)).numbers("x2", Arrays.copyOf(r.numbersOf("x2"), n))
                .factor("group", r.factorOf("group").subList(0, n)).build();
    }

    private static double[] flat(int[][] counts) {
        double[] out = new double[counts.length * counts[0].length];
        for (int i = 0; i < counts.length; i++) {
            for (int j = 0; j < counts[0].length; j++) {
                out[i + counts.length * j] = counts[i][j];
            }
        }
        return out;
    }

    private static double[] kFold(CrossValidation cv, String name) {
        return switch (name) {
            case "y_hat" -> cv.predictions().toArray();
            case "folds" -> fromOne(cv.folds());
            case "L1_err" -> cv.l1Err();
            case "L2_err" -> cv.l2Err();
            case "rmse" -> cv.rmse();
            case "PseudoRsq" -> cv.pseudoRsq();
            case "confusion_matrix" -> cv.confusionMatrix().get(0).values().toArray();
            case "misclassification_error" -> cv.misclassificationError();
            case "brier_score" -> cv.brierScore();
            case "log_loss" -> cv.logLoss();
            case "log_density" -> cv.logDensity();
            case "pointwise_log_density" -> cv.pointwiseLogDensity().toArray();
            default -> throw new AssertionError(name);
        };
    }

    private static double[] ofFit(CvFit<?> fit, double[] prediction, String name) {
        if (name.equals("prediction")) {
            return prediction;
        }
        if (name.equals("folds")) {
            return fromOne(fit.folds());
        }
        return name.startsWith("trial_") ? fit.cvTrials().get(name.substring(6)) : fit.cvStats().get(name);
    }

    private static CvOptions.Builder grid(boolean regression) {
        CvOptions.Builder b = CvOptions.builder().numTreesCvs(5, 10).kCvs(2, 3).kFolds(3);
        return regression ? b.nuQCvs(new double[] {3, 0.9}, new double[] {10, 0.75}) : b;
    }

    private static CvOptions.Builder more(boolean regression) {
        return grid(regression).alphaCvs(0.95, 0.5).numCutsCvs(0, 20);
    }

    /** The cross-validations by the log density and of heteroskedastic models, whose chosen model is of one of two kinds. */
    private static void noiseCases(Reference r, DataTable first, Expected expected) {
        Map<String, CvOptions> cases = new LinkedHashMap<>();
        cases.put("cv_density", grid(true).lossFunction(CvOptions.Loss.LOG_DENSITY).build());
        cases.put("density_bayesopt", grid(true).lossFunction(CvOptions.Loss.LOG_DENSITY).search(CvOptions.Search.BAYESOPT).searchBudget(6).build());
        cases.put("cv_hetero", grid(true).heteroskedasticCvs(false, true).numVarianceTrees(5).build());
        cases.put("hetero_random", grid(true).heteroskedasticCvs(false, true).numVarianceTrees(5).search(CvOptions.Search.RANDOM).searchBudget(2)
                .lossFunction(CvOptions.Loss.RMSE).build());
        cases.put("cv_hetero_prior", grid(true).heteroskedasticCvs(false, true).numVarianceTrees(5).variancePriorSd(0.5).build());
        cases.put("cv_all_hetero", grid(true).heteroskedastic(true).numVarianceTrees(5).build());
        for (Map.Entry<String, CvOptions> c : cases.entrySet()) {
            try (CvFit<BartModel> fit = Bart.bartMachineCV(r.data, r.response, r.options, c.getValue(), RUN);
                    CvFit<? extends SavedModel> either = Bart.bartMachineClassesCV(r.data, r.response, r.options, c.getValue(), RUN)) {
                boolean heteroskedastic = c.getKey().equals("cv_all_hetero")
                        || fit.cvStats().has("heteroskedastic") && fit.cvStats().get("heteroskedastic")[0] == 1;
                assertEquals(heteroskedastic, fit.model() == null);
                assertEquals(!heteroskedastic, fit.extended() == null);
                assertEquals(heteroskedastic, either.model() instanceof ExtendedModel);
                assertNull(either.extended());
                double[] prediction = heteroskedastic ? fit.extended().predict(first, 0.95, false, RUN).get("mean") : fit.model().predict(first, 2);
                expected.all(c.getKey() + ".", name -> ofFit(fit, prediction, name));
            }
        }
        try (CvFit<ExtendedModel> all = Bart.bartMachineExtendedCV(r.data, r.response, r.options, cases.get("cv_all_hetero"), RUN)) {
            assertArrayEquals(expected.numbers.get("cv_all_hetero.prediction"), all.model().predict(first, 0.95, false, RUN).get("mean"));
        }
        assertMessage("plain one", () -> Bart.bartMachineExtendedCV(r.data, r.response, r.options, cases.get("cv_hetero"), RUN));
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theStudiesAreRs(String kind) throws IOException {
        Reference r = new Reference(kind);
        Expected expected = new Expected(kind);
        boolean regression = kind.equals("regression");
        int n = r.data.rows();
        DataTable first = rows(r, 9);
        Grid one = Grid.builder().k(2).build();

        for (int threads : new int[] {1, 3}) {
            CrossValidation cv = Bart.kFoldCv(r.data, r.response, r.options, one, 5, RunOptions.threads(threads));
            expected.all("k_fold.", name -> kFold(cv, name));
            assertEquals(0, cv.best());
            assertArrayEquals(regression ? cv.rmse() : cv.brierScore(), cv.oosError());
            assertArrayEquals(cv.oosError(), cv.errors());
            assertEquals(regression, cv.confusionMatrix() == null);
            assertEquals(!regression, cv.l1Err() == null && cv.rmse() == null);
        }
        CrossValidation oneChain = Bart.kFoldCv(r.data, r.response, r.options.toBuilder().numChains(0).build(), one, 5, RUN);
        expected.all("k_fold_one_chain.", name -> kFold(oneChain, name));
        CrossValidation given = Bart.kFoldCv(r.data, r.response, r.options, one, oneChain.folds(), CvOptions.Loss.MISCLASSIFICATION, 0.5, RUN);
        assertArrayEquals(expected.numbers.get("k_fold.y_hat"), given.predictions().toArray());
        assertArrayEquals(regression ? given.rmse() : given.misclassificationError(), given.oosError(), 5e-4);
        if (!regression) {
            assertEquals(List.of("1", "0"), given.confusionMatrix().get(0).classes());
            CrossValidation log = Bart.kFoldCv(r.data, r.response, r.options, Grid.builder().k(1, 2, 5).build(), 5, CvOptions.Loss.LOG, 0.7, RUN);
            assertArrayEquals(log.logLoss(), log.oosError());
            assertEquals(3, log.confusionMatrix().size());
            assertEquals(Arrays.stream(log.logLoss()).min().getAsDouble(), log.logLoss()[log.best()]);
        }

        assertNull(oneChain.logDensity());
        assertNull(oneChain.pointwiseLogDensity());
        if (regression) {
            CrossValidation density = Bart.kFoldCv(r.data, r.response, r.options, one, 5, CvOptions.Loss.LOG_DENSITY, 0.5, RUN);
            expected.all("k_fold_density.", name -> kFold(density, name));
            ExtendedOptions noise = ExtendedOptions.builder().heteroskedastic(true).numVarianceTrees(5).build();
            CrossValidation hetero = Bart.kFoldCv(r.data, r.response, r.options, noise, one, 5, CvOptions.Loss.LOG_DENSITY, RUN);
            expected.all("k_fold_hetero.", name -> kFold(hetero, name));
            ExtendedOptions withPrior = ExtendedOptions.builder().heteroskedastic(true).numVarianceTrees(5).variancePriorSd(0.5).build();
            CrossValidation prior = Bart.kFoldCv(r.data, r.response, r.options, withPrior, one, 5, CvOptions.Loss.LOG_DENSITY, RUN);
            expected.all("k_fold_hetero_prior.", name -> kFold(prior, name));
            assertEquals(-hetero.logDensity()[0], hetero.oosError()[0]);
            CrossValidation again = Bart.kFoldCv(r.data, r.response, r.options, noise, one, hetero.folds(), CvOptions.Loss.LOG_DENSITY, RUN);
            assertArrayEquals(hetero.predictions().toArray(), again.predictions().toArray());
            noiseCases(r, first, expected);
        }

        Map<String, CvOptions> cases = new LinkedHashMap<>();
        cases.put("cv", grid(regression).build());
        cases.put("cv_more", more(regression).cvChainShare(0.5).lossFunction(regression ? CvOptions.Loss.BRIER : CvOptions.Loss.LOG).build());
        cases.put("random", grid(regression).search(CvOptions.Search.RANDOM).searchBudget(6).build());
        cases.put("halving", grid(regression).search(CvOptions.Search.HALVING).searchBudget(6).build());
        cases.put("bayesopt", grid(regression).search(CvOptions.Search.BAYESOPT).searchBudget(6).build());
        cases.put("cv_flags", grid(regression).sampleKCvs(false, true).sparseCvs(true, false).build());
        cases.put("flags_random", grid(regression).sampleKCvs(false, true).sparseCvs(true, false).search(CvOptions.Search.RANDOM).searchBudget(2).build());
        for (Map.Entry<String, CvOptions> c : cases.entrySet()) {
            List<Double> shares = new ArrayList<>();
            try (CvFit<BartModel> fit = Bart.bartMachineCV(r.data, r.response, r.options, c.getValue(), RUN.withProgress(shares::add))) {
                double[] prediction = fit.model().predict(first, 2);
                expected.all(c.getKey() + ".", name -> ofFit(fit, prediction, name));
                assertEquals(c.getKey().startsWith("cv"), fit.cvTrials() == null);
                assertEquals(r.response.classLabels(), fit.model().classLabels());
                assertEquals(shares.stream().sorted().toList(), shares);
                assertTrue(!shares.isEmpty() && shares.get(0) >= 0 && shares.get(shares.size() - 1) <= 1);
            }
        }

        VariableSelection plain = Bart.varSelectionByPermute(r.data, r.response, r.options, new SelectionOptions(2, 39, 10, 0.05), RUN);
        expected.same("select.inclusion", plain.inclusion());
        expected.same("select.chosen", java.util.stream.Stream.of(plain.local(), plain.globalMax(), plain.globalSe())
                .flatMapToDouble(rule -> plain.featureNames().stream().mapToDouble(f -> rule.contains(f) ? 1 : 0)).toArray());
        expected.same("select.local_cutoffs", plain.localCutoffs());
        expected.same("select.global_max_cutoff", new double[] {plain.globalMaxCutoff()});
        expected.same("select.global_se_cutoffs", plain.globalSeCutoffs());
        VariableSelectionCv selection = Bart.varSelectionByPermuteCv(r.data, r.response, r.options, new SelectionCvOptions(3, null, 2, 39, 10, 0.05, 10, 0.5), RUN);
        expected.same("selection.error_by_method", selection.errorByMethod().toArray());
        expected.same("selection.best_method", new double[] {selection.bestMethod().ordinal()});
        expected.same("selection.important_vars_cv", selection.importantVars().stream().mapToDouble(selection.featureNames()::indexOf).toArray());
        assertEquals(new HashSet<>(selection.chosen().get(selection.bestMethod())), new HashSet<>(selection.importantVars()));
        assertEquals(selection.featureNames().size(), selection.inclusion().length);
        VariableSelectionCv again = Bart.varSelectionByPermuteCv(r.data, r.response, r.options,
                new SelectionCvOptions(0, null, 2, 39, 10, 0.05, 10, 0.5).withFoldsVec(selection.folds()), RUN);
        assertArrayEquals(selection.errorByMethod().toArray(), again.errorByMethod().toArray());

        try (BartModel model = r.fit(2)) {
            expected.same("tree_counts", flat(model.getVarCountsOverChain(CountType.TREES)));
            assertArrayEquals(model.getVarCountsOverChain(), model.getVarCountsOverChain(CountType.SPLITS));
            expected.same("tree_shares", model.getVarPropsOverChain(CountType.TREES));
            expected.same("split_shares", model.getVarPropsOverChain());
            expected.same("split_probs", model.splitProbabilities());
            expected.same("split_concentrations", model.splitConcentrations().toArray());
            if (regression) {
                assertArrayEquals(expected.numbers.get("scaled_weights"), model.getProjectionWeights(r.data, r.response.values(), first, 2).toArray(), 1e-10);
                expected.left.remove("scaled_weights");
                Matrix all = model.getProjectionWeights(r.data, r.response.values(), null, 1);
                assertEquals(n, all.rows());
                assertThrows(IllegalArgumentException.class, () -> model.getProjectionWeights(r.data, new double[3], first, 1));
            } else {
                assertMessage("regression", () -> model.getProjectionWeights(r.data, r.response.values(), first, 2));
            }

            DataTable three = DataTable.builder().numbers("x1", Arrays.copyOf(r.numbersOf("x1"), 3)).numbers("x2", Arrays.copyOf(r.numbersOf("x2"), 3))
                    .numbers("extra", new double[] {1, 2, 3}).factor("group", List.of("violet", "blue", "red")).build();
            RunOptions verbose = RUN.withVerbose(true);
            List<Runnable> calls = new ArrayList<>(List.of(() -> model.predict(three, verbose), () -> model.bartMachineGetPosterior(three, verbose),
                    () -> model.calcCredibleIntervals(three, 0.95, verbose)));
            calls.add(regression ? () -> model.calcPredictionIntervals(three, 0.95, 0, verbose) : () -> model.predictClass(three, 0.5, verbose));
            for (Runnable call : calls) {
                String[] text = printed(call);
                assertEquals("", text[0]);
                sameText(kind + ".new_data", text[1].replaceFirst("^Warning: ", ""));
            }
            assertArrayEquals(new String[] {"", ""}, printed(() -> model.predict(three, RUN)));
            assertArrayEquals(new String[] {"", ""}, printed(() -> model.predict(first, verbose)));
            assertArrayEquals(model.predict(three), model.predict(three, RUN));

            try (BartModel loaded = BartModel.fromBytes(model.toBytes())) {
                assertMessage("loaded", loaded::splitProbabilities);
                assertMessage("loaded", loaded::splitConcentrations);
                assertArrayEquals(model.getVarCountsOverChain(CountType.TREES), loaded.getVarCountsOverChain(CountType.TREES));
            }
        }
        try (BartModel uniform = Bart.bartMachine(r.data, r.response, r.options.toBuilder().sparse(false).build(), RUN)) {
            assertMessage("sparse", uniform::splitProbabilities);
        }
        assertEquals(Set.of(), expected.left);
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theMessagesAreRs(String kind) throws IOException {
        Reference r = new Reference(kind);
        boolean regression = kind.equals("regression");
        RunOptions verbose = RUN.withVerbose(true);
        String[] text = printed(() -> Bart.bartMachine(r.data, r.response, r.options, verbose).close());
        sameText(kind + ".fit", text[0]);
        assertEquals("", text[1]);
        BartOptions.Builder all = r.options.toBuilder().numTrees(7).dispersedStarts(true).thin(2).numCuts(20);
        BartOptions every = regression ? all.sigSqEst(2).build() : all.build();
        sameText(kind + ".fit_all", printed(() -> Bart.bartMachineClasses(r.data, r.response, every, verbose).close())[0]);
        cvText(r, grid(regression).build(), kind + ".cv");
        CvOptions random = more(regression).search(CvOptions.Search.RANDOM).searchBudget(3).build();
        cvText(r, random, kind + ".cv_random");
        if (regression) {
            cvText(r, grid(true).heteroskedasticCvs(false, true).numVarianceTrees(5).build(), kind + ".cv_hetero");
            cvText(r, grid(true).heteroskedasticCvs(false, true).numVarianceTrees(5).numCutsCvs(0, 20).search(CvOptions.Search.RANDOM)
                    .lossFunction(CvOptions.Loss.RMSE).build(), kind + ".hetero_random");
        }
        assertArrayEquals(new String[] {"", ""}, printed(() -> {
            Bart.bartMachine(r.data, r.response, r.options, RUN).close();
            Bart.bartMachineCV(r.data, r.response, r.options, grid(regression).build(), RUN).close();
        }));
        if (regression) {
            DataTable four = rows(r, 4);
            Response y = Response.numeric(Arrays.copyOf(r.response.values(), 4));
            sameText("few_rows.fit", printed(() -> Bart.bartMachine(four, y, r.options.toBuilder().numTrees(5).build(), verbose).close())[0]);
            String warning = printed(() -> Bart.varSelectionByPermute(r.data, r.response, r.options, new SelectionOptions(1, 10, 5, 0.05), verbose))[1];
            sameText("permutations.10_0.05", warning.replaceFirst("^Warning: ", ""));
            SelectionCvOptions none = new SelectionCvOptions(2, null, 1, 5, 5, 0, 5, 0.5);
            sameText("permutations.5_0", printed(() -> Bart.varSelectionByPermuteCv(r.data, r.response, r.options, none, verbose))[1].replaceFirst("^Warning: ", ""));
            assertArrayEquals(new String[] {"", ""},
                    printed(() -> Bart.varSelectionByPermute(r.data, r.response, r.options, new SelectionOptions(1, 10, 5, 0.05), RUN)));
            assertArrayEquals(new String[] {"", ""},
                    printed(() -> Bart.varSelectionByPermute(r.data, r.response, r.options, new SelectionOptions(1, 19, 5, 0.05), verbose)));
        } else {
            String[] named = Arrays.stream(r.response.values()).mapToObj(v -> v == 1 ? "yes" : "no").toArray(String[]::new);
            String labels = printed(() -> Bart.bartMachine(r.data, Response.classes(named), r.options, verbose).close())[0];
            assertTrue(labels.contains("where \"yes\" is considered the target level"), labels);
        }
        sameText("permutations.100_0.001", Native.text((buffer, size) -> (int) Native.PERMUTATIONS_WARNING.invokeExact(100, 0.001, buffer, size)));
    }

    /** The settings, the chosen one and then the messages of a fit with it. */
    private static void cvText(Reference r, CvOptions cv, String name) {
        RunOptions verbose = RUN.withVerbose(true);
        BartOptions.Builder best = r.options.toBuilder();
        String text = printed(() -> {
            try (CvFit<? extends SavedModel> fit = Bart.bartMachineClassesCV(r.data, r.response, r.options, cv, verbose)) {
                Results s = fit.cvStats();
                double cuts = s.get("num_cuts")[0];
                best.numTrees((int) s.get("num_trees")[0]).k(s.get("k")[0]).alpha(s.get("alpha")[0]).numCuts(Double.isNaN(cuts) ? 0 : (int) cuts);
                if (!r.response.isClassification()) {
                    best.nu(s.get("nu")[0]).q(s.get("q")[0]);
                }
            }
        })[0];
        String fit = printed(() -> Bart.bartMachine(r.data, r.response, best.build(), verbose).close())[0];
        assertTrue(text.endsWith(fit), text);
        sameText(name, text.substring(0, text.length() - fit.length()));
    }

    @Test
    void theMulticlassStudiesAreRs() throws IOException {
        MulticlassTest.read();
        Expected expected = new Expected("multiclass");
        DataTable data = MulticlassTest.table(0, MulticlassTest.rows()), first = MulticlassTest.table(0, 9);
        Response y = Response.classes(MulticlassTest.y());
        RunOptions verbose = RUN.withVerbose(true);
        for (String method : List.of("sequential", "probit_independent", "probit")) {
            try (MulticlassModel model = Bart.bartMachineMulticlass(data, y, MulticlassTest.options, MulticlassTest.optionsOf(method), RUN)) {
                ConvergenceDiagnostics d = model.bartMachineConvergenceDiagnostics(data, new ConvergenceOptions(4, null, 1.01, 0.1, 0.5, 1.96, 10), 2);
                expected.all("convergence_" + method + ".", name -> name.equals("row") ? Arrays.stream(d.values().get(name)).map(v -> v + 1).toArray()
                        : d.values().get(name));
                sameText("multiclass.convergence_" + method, d.text());
                double[] codes = d.values().get("class");
                assertEquals(d.values().get("rhat").length, codes.length);
                assertEquals(2, codes[codes.length - 1]);
                assertEquals(50 * 3, Arrays.stream(model.bartMachineConvergenceDiagnostics(data).values().get("quantity")).filter(q -> q == 4).count());
                assertArrayEquals(new String[] {"", ""}, printed(() -> model.predict(data, verbose)));
                try (MulticlassModel loaded = MulticlassModel.fromBytes(model.toBytes())) {
                    assertMessage("no record", () -> loaded.bartMachineConvergenceDiagnostics(data));
                }
            }
        }
        CvOptions cv = CvOptions.builder().numTreesCvs(5, 10).kCvs(1, 2).kFolds(3).build();
        for (int threads : new int[] {1, 3}) {
            try (CvFit<? extends SavedModel> fit = Bart.bartMachineClassesCV(data, y, MulticlassTest.options, cv, RunOptions.threads(threads))) {
                MulticlassModel model = assertInstanceOf(MulticlassModel.class, fit.model());
                double[] prediction = model.predict(first, 1).toArray();
                expected.all("cv.", name -> ofFit(fit, prediction, name));
                assertNull(fit.cvTrials());
            }
        }
        assertEquals(Set.of(), expected.left);
        MulticlassOptions defaults = MulticlassOptions.defaults();
        String fitText = printed(() -> Bart.bartMachineMulticlass(data, y, MulticlassTest.options, defaults, verbose).close())[0];
        sameText("multiclass.fit", fitText);
        String cvText = printed(() -> Bart.bartMachineMulticlassCV(data, y, MulticlassTest.options, defaults, cv, verbose).close())[0];
        assertTrue(cvText.endsWith(fitText), cvText);
        sameText("multiclass.cv", cvText.substring(0, cvText.length() - fitText.length()));
        try (MulticlassModel model = Bart.bartMachineMulticlass(data, y, MulticlassTest.options, defaults, RUN)) {
            DataTable extra = DataTable.builder().numbers("x1", new double[1]).numbers("x2", new double[1]).factor("g", List.of("zebra"))
                    .numbers("extra", new double[1]).build();
            for (Runnable call : List.<Runnable>of(() -> model.predict(extra, verbose), () -> model.bartMachineGetPosterior(extra, verbose),
                    () -> model.calcCredibleIntervals(extra, 0.95, verbose), () -> model.predictClass(extra, verbose))) {
                assertTrue(printed(call)[1].contains("extra, g_zebra"));
            }
        }
        assertMessage("grid", () -> Bart.bartMachineClassesCV(data, y, MulticlassTest.options, CvOptions.builder().search(CvOptions.Search.RANDOM).build(), RUN));
        assertMessage("3 classes", () -> Bart.bartMachineCV(data, y, MulticlassTest.options, cv, RUN));
        assertMessage("3 classes", () -> Bart.kFoldCv(data, y, MulticlassTest.options, Grid.builder().k(2).build(), 3, RUN));
    }

    @Test
    void wrappersWarnOfNewData() throws IOException {
        try (WrapperModel hurdle = (WrapperModel) Bart.bartMachineLoad(Reference.DIRECTORY.resolve("wrappers/hurdle.bart"))) {
            DataTable extra = DataTable.builder().numbers("x1", new double[1]).numbers("x2", new double[1]).factor("g", List.of("zebra"))
                    .numbers("extra", new double[1]).build();
            assertTrue(printed(() -> hurdle.predictHurdle(extra, 0.95, 1, false, RUN.withVerbose(true)))[1].contains("extra, g_zebra"));
            assertArrayEquals(new String[] {"", ""}, printed(() -> hurdle.predictHurdle(extra, 0.95, 1, false, RUN)));
        }
        try (WrapperModel survival = (WrapperModel) Bart.bartMachineLoad(Reference.DIRECTORY.resolve("wrappers/survival.bart"))) {
            DataTable extra = DataTable.builder().numbers("x1", new double[1]).numbers("x2", new double[1]).factor("g", List.of("zebra")).build();
            assertTrue(printed(() -> survival.predictSurvival(extra, Double.NaN, 0.95, RUN.withVerbose(true)))[1].contains("g_zebra"));
            assertEquals(2, printed(() -> survival.bartMachineHazardRatio(extra, extra, 1, 0.95, RUN.withVerbose(true)))[1].split("Warning: ", -1).length - 1);
        }
        try (WrapperModel causal = (WrapperModel) Bart.bartMachineLoad(Reference.DIRECTORY.resolve("wrappers/causal.bart"))) {
            DataTable extra = DataTable.builder().numbers("x1", new double[1]).numbers("x2", new double[1]).factor("g", List.of("zebra")).build();
            assertTrue(printed(() -> causal.predictCausal(extra, null, 0.95, RUN.withVerbose(true)))[1].contains("g_zebra"));
        }
        try (WrapperModel recurrent = (WrapperModel) Bart.bartMachineLoad(Reference.DIRECTORY.resolve("wrappers/recurrent.bart"))) {
            DataTable extra = DataTable.builder().numbers("x1", new double[1]).numbers("x2", new double[1]).factor("g", List.of("zebra")).build();
            assertTrue(printed(() -> recurrent.predictRecurrent(extra, new double[1][0], new double[] {1}, 0.95, RUN.withVerbose(true)))[1].contains("g_zebra"));
        }
    }

    @Test
    void refusalsAndStopping() throws IOException {
        Reference r = new Reference("regression"), c = new Reference("classification");
        assertMessage("search_budget", () -> Bart.bartMachineClassesCV(r.data, r.response, r.options, CvOptions.builder().searchBudget(3).build(), RUN));
        assertMessage("num_folds", () -> Bart.bartMachineClassesCV(r.data, r.response, r.options, CvOptions.builder().kFolds(1).build(), RUN));
        assertMessage("regression only",
                () -> Bart.bartMachineClassesCV(c.data, c.response, c.options, CvOptions.builder().nuQCvs(new double[] {3, 0.9}).build(), RUN));
        for (CvOptions.Loss loss : List.of(CvOptions.Loss.RMSE, CvOptions.Loss.LOG_DENSITY)) {
            assertMessage("for regression", () -> Bart.bartMachineCV(c.data, c.response, c.options, CvOptions.builder().lossFunction(loss).build(), RUN));
            assertMessage("for regression", () -> Bart.kFoldCv(c.data, c.response, c.options, Grid.builder().build(), 3, loss, 0.5, RUN));
        }
        assertMessage("for regression", () -> Bart.bartMachineCV(c.data, c.response, c.options, CvOptions.builder().heteroskedasticCvs(false, true).build(), RUN));
        assertMessage("for regression", () -> Bart.bartMachineCV(c.data, c.response, c.options, CvOptions.builder().heteroskedastic(true).build(), RUN));
        assertMessage("numeric response", () -> Bart.kFoldCv(c.data, c.response, c.options, ExtendedOptions.builder().heteroskedastic(true).build(),
                Grid.builder().build(), 3, CvOptions.Loss.RMSE, RUN));
        assertMessage("not both", () -> CvOptions.builder().heteroskedasticCvs(false, true).heteroskedastic(true).build());
        assertMessage("one fold per row", () -> Bart.bartMachineClassesCV(r.data, r.response, r.options, CvOptions.builder().foldsVec(0, 1).build(), RUN));
        assertThrows(IllegalArgumentException.class, () -> CvOptions.builder().kCvs());
        assertThrows(IllegalArgumentException.class, () -> CvOptions.builder().nuQCvs(new double[] {3}));
        assertMessage("num_folds",
                () -> Bart.varSelectionByPermuteCv(r.data, r.response, r.options, new SelectionCvOptions(1, null, 2, 19, 5, 0.05, 5, 0.5), RUN));
        CvOptions small = grid(true).build();
        assertThrows(BartInterruptedException.class, () -> Bart.bartMachineClassesCV(r.data, r.response, r.options, small, RUN.withProgress(share -> false)));
        List<Double> shares = new ArrayList<>();
        assertThrows(BartInterruptedException.class, () -> Bart.bartMachineClassesCV(r.data, r.response, r.options, small, RunOptions.threads(1).withProgress(share -> {
            shares.add(share);
            return share < 0.3;
        })));
        assertTrue(shares.size() >= 1 && shares.get(shares.size() - 1) < 1);
        assertThrows(BartInterruptedException.class,
                () -> Bart.varSelectionByPermuteCv(r.data, r.response, r.options, SelectionCvOptions.defaults(), RUN.withProgress(share -> false)));
        MulticlassTest.read();
        assertThrows(BartInterruptedException.class, () -> Bart.bartMachineClassesCV(MulticlassTest.table(0, MulticlassTest.rows()), Response.classes(MulticlassTest.y()),
                MulticlassTest.options, CvOptions.defaults(), RUN.withProgress(share -> false)));
        // the folds that a cross-validation drew, given
        try (CvFit<BartModel> drawn = Bart.bartMachineCV(r.data, r.response, r.options, small, RUN);
                CvFit<BartModel> given = Bart.bartMachineCV(r.data, r.response, r.options, grid(true).foldsVec(drawn.folds()).build(), RUN)) {
            assertArrayEquals(drawn.folds(), given.folds());
            assertArrayEquals(drawn.cvStats().get("oos_error"), given.cvStats().get("oos_error"));
        }
        BartModel closed = r.fit(1);
        closed.close();
        assertThrows(IllegalStateException.class, closed::splitProbabilities);
    }

    private static void assertMessage(String part, Runnable action) {
        String message = assertThrows(IllegalArgumentException.class, action::run).getMessage();
        assertTrue(message.contains(part), message);
    }
}
