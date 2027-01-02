package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Random;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.io.TempDir;

@Timeout(120)
class BartModelTest {
    private static final BartOptions SMALL = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(1).build();
    private static final RunOptions RUN = RunOptions.threads(1);
    private static Reference regression;
    private static Reference classification;
    private static BartModel model;
    private static BartModel classifier;

    @BeforeAll
    static void fit() throws IOException {
        regression = new Reference("regression");
        classification = new Reference("classification");
        model = regression.fit(1);
        classifier = classification.fit(1);
    }

    @AfterAll
    static void close() {
        model.close();
        classifier.close();
    }

    private static void assertMessage(String part, Throwable e) {
        assertTrue(e.getMessage().contains(part), e.getMessage());
    }

    private static BartOptions longFit() {
        return SMALL.toBuilder().numTrees(50).numBurnIn(300_000).build(); // about 20 seconds
    }

    @Test
    void theEngineHasAVersion() {
        assertTrue(Bart.engineVersion().matches("\\d+\\.\\d+\\.\\d+.*"), Bart.engineVersion());
    }

    @Test
    void theDefaultsAreTheEngines() {
        BartOptions o = BartOptions.defaults();
        assertEquals(50, o.numTrees());
        assertEquals(0.95, o.alpha());
        assertTrue(o.k().isEmpty() && o.quantile().isEmpty());
        assertTrue(o.seed().isEmpty() && o.sigSqEst().isEmpty());
        assertEquals(3, o.mhProbSteps().length);
    }

    /** Every option reaches its place in the struct: each is read back, and changes the model or is refused when it is wrong. */
    @Test
    void everyOptionReachesTheEngine() {
        BartOptions all = BartOptions.builder().numTrees(1).numBurnIn(2).numSamples(3).alpha(0.4).beta(5).k(6).q(0.7).nu(8).mhProbSteps(1, 2, 3)
                .numChains(9).thin(10).numCuts(11).dispersedStarts(true).changeAnyNode(true).sampleK(true).sparse(false).numWarmStart(12).factorOrders(13)
                .useMissingData(true).missingIndicators(true).varianceEstimate(BartOptions.VarianceEstimate.VARIANCE).sigSqEst(14).seed(-15)
                .covPriorVec(16, 17).interactionConstraints(List.of(List.of("a"))).build().toBuilder().build();
        assertEquals(List.of(1, 2, 3, 9, 10, 11, 12, 13),
                List.of(all.numTrees(), all.numBurnIn(), all.numSamples(), all.numChains(), all.thin(), all.numCuts(), all.numWarmStart(), all.factorOrders()));
        assertEquals(List.of(0.4, 5.0, 6.0, 0.7, 8.0), List.of(all.alpha(), all.beta(), all.k().getAsDouble(), all.q(), all.nu()));
        assertArrayEquals(new double[] {1, 2, 3}, all.mhProbSteps());
        assertTrue(all.dispersedStarts() && all.changeAnyNode() && all.sampleK() && !all.sparse() && all.useMissingData() && all.missingIndicators());
        assertEquals(BartOptions.VarianceEstimate.VARIANCE, all.varianceEstimate());
        assertEquals(14, all.sigSqEst().getAsDouble());
        assertEquals(-15, all.seed().getAsInt());
        assertArrayEquals(new double[] {16, 17}, all.covPriorVec());
        assertEquals(List.of(List.of("a")), all.interactionConstraints());

        byte[] before = model.toBytes();
        BartOptions base = regression.options;
        for (BartOptions changed : List.of(base.toBuilder().alpha(0.5).build(), base.toBuilder().beta(1).build(), base.toBuilder().k(5).build(),
                base.toBuilder().q(0.5).build(), base.toBuilder().nu(10).build(), base.toBuilder().mhProbSteps(1, 1, 5).build(),
                base.toBuilder().thin(2).build(), base.toBuilder().numCuts(5).build(), base.toBuilder().dispersedStarts(true).build(),
                base.toBuilder().changeAnyNode(true).build(), base.toBuilder().sampleK(true).build(), base.toBuilder().sparse(false).build(),
                base.toBuilder().numWarmStart(3).build(), base.toBuilder().factorOrders(4).build(),
                base.toBuilder().varianceEstimate(BartOptions.VarianceEstimate.VARIANCE).build(),
                base.toBuilder().varianceEstimate(BartOptions.VarianceEstimate.OLS_DF).build(), base.toBuilder().sigSqEst(9).build(),
                base.toBuilder().seed(3).build(), base.toBuilder().covPriorVec(1, 1, 50).build(),
                base.toBuilder().interactionConstraints(List.of(List.of("x1"), List.of("x2", "group"))).build())) {
            try (BartModel other = Bart.bartMachine(regression.data, regression.response, changed, RUN)) {
                assertFalse(Arrays.equals(before, other.toBytes()));
            }
        }
    }

    @Test
    void constraintsHold() {
        BartOptions o = regression.options.toBuilder().interactionConstraints(List.of(List.of("x1"), List.of("group", "x2"))).build();
        try (BartModel m = Bart.bartMachine(regression.data, regression.response, o, RUN)) {
            int[][] pairs = m.interactionCounts();
            for (int j = 1; j < 5; j++) {
                assertEquals(0, pairs[0][j]);
            }
            assertTrue(pairs[1][2] + pairs[1][3] + pairs[1][4] > 0);
        }
        assertMessage("no column \"x9\"", assertThrows(IllegalArgumentException.class, () -> Bart.bartMachine(regression.data, regression.response,
                SMALL.toBuilder().interactionConstraints(List.of(List.of("x9"))).build(), RUN)));
    }

    @Test
    void whatIsInAModel() {
        assertEquals(10, model.numTrees());
        assertEquals(100, model.numDraws());
        assertFalse(model.isClassification());
        assertNull(model.classLabels());
        double[] share = model.getVarPropsOverChain();
        assertEquals(1, Arrays.stream(share).sum(), 1e-12);
        int[][] counts = model.getVarCountsOverChain();
        long first = 0;
        long total = 0;
        for (int[] draw : counts) {
            first += draw[0];
            total += Arrays.stream(draw).sum();
        }
        assertEquals((double) first / total, share[0]);
        int[][] pairs = model.interactionCounts();
        assertTrue(pairs[0][1] > 0);
        assertEquals(0, pairs[1][0]);
        Convergence c = model.convergence();
        assertTrue(c.rhat() > 0.9 && c.essBulk() > 0 && c.essTail() > 0, c.toString());
        assertTrue(classifier.convergence().essBulk() > 0);
        assertMessage("no sigma^2", assertThrows(IllegalArgumentException.class, () -> classifier.getSigsqs()));
        assertEquals("BartModel[regression, 10 trees, 100 draws, 5 features]", model.toString());
    }

    @Test
    void intervalsAndDraws() {
        Matrix draws = model.bartMachineGetPosterior(regression.data);
        assertEquals(60, draws.rows());
        assertEquals(100, draws.columns());
        assertArrayEquals(model.predict(regression.data), draws.rowMeans(), 1e-12);
        assertEquals(draws.get(3, 7), draws.row(3)[7]);
        assertEquals(draws.get(3, 7), draws.column(7)[3]);
        assertEquals(draws.get(3, 7), draws.toArray()[3 + 60 * 7]);
        assertThrows(IndexOutOfBoundsException.class, () -> draws.get(60, 0));
        Intervals narrow = model.calcCredibleIntervals(regression.data, 0.95);
        Intervals wide = model.calcPredictionIntervals(regression.data, 0.95);
        Intervals simulated = model.calcPredictionIntervals(regression.data, 0.95, 2000, 1);
        double[] mean = model.predict(regression.data);
        for (int i = 0; i < 60; i++) {
            assertTrue(narrow.lower()[i] < mean[i] && mean[i] < narrow.upper()[i]);
            assertTrue(wide.lower()[i] < mean[i] && mean[i] < wide.upper()[i]);
            // a new response has noise on top of what is not known of its mean
            assertTrue(wide.upper()[i] - wide.lower()[i] > narrow.upper()[i] - narrow.lower()[i]);
            assertEquals(wide.lower()[i], simulated.lower()[i], 0.5);
            assertEquals(wide.upper()[i], simulated.upper()[i], 0.5);
        }
        assertMessage("conf_level", assertThrows(IllegalArgumentException.class, () -> model.calcCredibleIntervals(regression.data, 2)));
        assertThrows(IllegalArgumentException.class, () -> classifier.calcPredictionIntervals(classification.data, 0.95));
    }

    @Test
    void partialDependence() {
        double[] values = {0.1, 0.5, 0.9};
        PartialDependence plotted = model.pdPlot(regression.data, "x1", values);
        assertArrayEquals(values, plotted.values());
        Matrix pd = plotted.averages();
        assertEquals(3, pd.rows());
        assertEquals(100, pd.columns());
        double[] x2 = regression.numbersOf("x2");
        double[] average = new double[3];
        for (int v = 0; v < 3; v++) {
            double[] fixed = new double[60];
            Arrays.fill(fixed, values[v]);
            DataTable changed = DataTable.builder().numbers("x1", fixed).numbers("x2", x2).factor("group", regression.factorOf("group")).build();
            average[v] = Arrays.stream(model.predict(changed)).average().getAsDouble();
        }
        assertArrayEquals(average, pd.rowMeans(), 1e-10);
        assertMessage("no feature \"group\"",
                assertThrows(IllegalArgumentException.class, () -> model.pdPlot(regression.data, "group", values)));
        assertThrows(IllegalArgumentException.class, () -> model.pdPlot(regression.data, "x1", new double[0]));
    }

    @Test
    void columnsAreFoundByName() {
        double[] x1 = regression.numbersOf("x1");
        double[] x2 = regression.numbersOf("x2");
        DataTable shuffled = DataTable.builder().factor("group", regression.factorOf("group")).numbers("other", x1).numbers("x2", x2).numbers("x1", x1).build();
        assertArrayEquals(model.predict(regression.data), model.predict(shuffled));
        assertMessage("no column \"group\"", assertThrows(IllegalArgumentException.class,
                () -> model.predict(DataTable.builder().numbers("x1", x1).numbers("x2", x2).build())));
        assertMessage("must be a factor", assertThrows(IllegalArgumentException.class,
                () -> model.predict(DataTable.builder().numbers("x1", x1).numbers("x2", x2).numbers("group", x2).build())));
    }

    private static DataTable row(String group, String... levels) {
        return DataTable.builder().numbers("x1", new double[] {0.5}).numbers("x2", new double[] {0.6})
                .factor("group", Collections.singletonList(group), List.of(levels)).build();
    }

    @Test
    void theListedLevelsDoNotMatter() {
        double missing = classifier.predict(row(null, "blue", "green", "red"))[0];
        for (DataTable other : List.of(row(null), row(null, "red"), row(null, "zzz"), row(null, "zzz", "green"),
                DataTable.builder().numbers("x1", new double[] {0.5}).numbers("x2", new double[] {0.6}).factor("group", new String[] {null}).build())) {
            assertEquals(missing, classifier.predict(other)[0]);
        }
        assertEquals(classifier.predict(row("red", "red"))[0], classifier.predict(row("red", "blue", "green", "red"))[0]);
        // a new level is none of the known ones, which is not the same as missing
        double unseen = classifier.predict(row("zzz", "zzz"))[0];
        assertEquals(unseen, classifier.predict(row("zzz", "blue", "green", "red", "zzz"))[0]);
        assertNotEquals(missing, unseen);
        assertEquals(classifier.predict(classification.data)[0], classifier.predict(
                DataTable.builder().numbers("x1", new double[] {Double.NaN}).numbers("x2", new double[] {0.8868}).factor("group", new String[] {null}).build())[0]);
    }

    @Test
    void classes() throws IOException {
        assertEquals(new ClassLabels("0", "1"), classifier.classLabels());
        double[] p = classifier.predict(classification.data);
        String[] classes = classifier.predictClass(classification.data, 0.5);
        for (int i = 0; i < p.length; i++) {
            assertEquals(p[i] > 0.5 ? "1" : "0", classes[i]);
        }
        double[] y = classification.response.values();
        String[] text = new String[y.length];
        int[] numbers = new int[y.length];
        boolean[] truth = new boolean[y.length];
        for (int i = 0; i < y.length; i++) {
            text[i] = y[i] == 1 ? "yes" : "no";
            numbers[i] = y[i] == 1 ? 10 : 9;
            truth[i] = y[i] == 1;
        }
        for (Response r : List.of(Response.classes(text), Response.classes(numbers), Response.classes(truth), Response.classes(text, "yes"))) {
            assertArrayEquals(y, r.values());
        }
        Response reversed = Response.classes(text, "no");
        assertEquals(new ClassLabels("yes", "no"), reversed.classLabels());
        assertEquals(1 - y[5], reversed.values()[5]);
        assertMessage("two classes, not 1", assertThrows(IllegalArgumentException.class, () -> Response.classes(new int[] {1, 1})));
        assertMessage("not a class", assertThrows(IllegalArgumentException.class, () -> Response.classes(text, "maybe")));
        assertThrows(NullPointerException.class, () -> Response.classes(new String[] {"a", null, "b"}));
        assertThrows(IllegalStateException.class, () -> model.predictClass(regression.data, 0.5));

        // the file has the names; others, or these in the other order, are an error
        byte[] saved = classifier.toBytes();
        try (BartModel loaded = BartModel.fromBytes(saved)) {
            assertEquals(classifier.classLabels(), loaded.classLabels());
            assertArrayEquals(classes, loaded.predictClass(classification.data, 0.5));
            assertArrayEquals(saved, loaded.toBytes());
            loaded.withClassLabels(new ClassLabels("0", "1")).close();
            assertMessage("in the other order", assertThrows(IllegalArgumentException.class, () -> loaded.withClassLabels(new ClassLabels("1", "0"))));
            assertMessage("the classes of the model are \"1\"",
                    assertThrows(IllegalArgumentException.class, () -> loaded.withClassLabels(new ClassLabels("no", "yes"))));
        }
        // names of any text, and the first in sorted order as the class whose probability is predicted
        String[] odd = new String[y.length];
        for (int i = 0; i < y.length; i++) {
            odd[i] = y[i] == 1 ? "" : "\u662f \ud83c\udf33";
        }
        try (BartModel m = Bart.bartMachine(classification.data, Response.classes(odd, ""), SMALL.toBuilder().useMissingData(true).build(), RUN);
                BartModel loaded = BartModel.fromBytes(m.toBytes())) {
            assertEquals(new ClassLabels("\u662f \ud83c\udf33", ""), loaded.classLabels());
        }
        // damaged names: "1" and "0" end the file
        byte[] head = Arrays.copyOf(saved, saved.length - 26);
        try (BartModel swapped = BartModel.fromBytes(withLabels(head, "b", "a"))) {
            assertEquals(new ClassLabels("a", "b"), swapped.classLabels());
        }
        for (String[] labels : new String[][] {{}, {"a"}, {"a", "b", "c"}, {"a", "a"}, {"a\0b", "a"}, {"a", "\u00ff"}}) {
            assertMessage("label", assertThrows(IllegalArgumentException.class, () -> BartModel.fromBytes(withLabels(head, labels))));
        }

        // a file of version 1 or 2 does not hold the names, and says so
        try (BartModel loaded = BartModel.fromBytes(classifier.toBytes(2))) {
            assertArrayEquals(classifier.toBytes(2), loaded.toBytes());
            assertNull(loaded.classLabels());
            assertMessage("withClassLabels", assertThrows(IllegalStateException.class, () -> loaded.predictClass(classification.data, 0.5)));
            try (BartModel named = loaded.withClassLabels(classifier.classLabels())) {
                assertArrayEquals(classes, named.predictClass(classification.data, 0.5));
                assertArrayEquals(saved, named.toBytes());
            }
            assertNull(loaded.classLabels());
            assertArrayEquals(p, loaded.predict(classification.data));
        }
    }

    /** The file of a classification up to its labels, and these: in Latin-1, so that one above U+007F is not valid UTF-8. */
    private static byte[] withLabels(byte[] head, String... labels) {
        java.nio.ByteBuffer out = java.nio.ByteBuffer.allocate(head.length + 8 + 100).order(java.nio.ByteOrder.LITTLE_ENDIAN);
        out.put(head).putLong(labels.length);
        for (String label : labels) {
            byte[] text = label.getBytes(java.nio.charset.StandardCharsets.ISO_8859_1);
            out.putLong(text.length).put(text);
        }
        return Arrays.copyOf(out.array(), out.position());
    }

    @Test
    void levelsAreSortedByTheirBytes() {
        // UTF-16 would put the emoji, a pair of surrogates, before U+FF5E
        String emoji = "\ud83d\ude00";
        DataTable t = DataTable.builder().factor("f\u00fc", new String[] {emoji, "\uff5e", "z", "Z", "\u00e4", null, "10", "9"})
                .numbers("x", Arrays.asList(1, 2.5, null, 4, 5, 6, 7, 8)).build();
        try (BartModel m = Bart.bartMachine(t, Response.numeric(new double[] {1, 2, 3, 4, 5, 6, 7, 8}), SMALL.toBuilder().useMissingData(true).build(), RUN)) {
            assertEquals(List.of("10", "9", "Z", "z", "\u00e4", "\uff5e", emoji), m.trainingColumns().get(0).levels());
            assertEquals("f\u00fc_" + emoji, m.featureNames().get(6 + (m.featureNames().get(0).equals("x") ? 1 : 0)));
        }
    }

    @Test
    void crossValidation() {
        Grid grid = Grid.builder().k(2, 5).numTrees(5, 10).build();
        assertEquals(4, grid.size());
        assertEquals(5, grid.at(2, SMALL).k().getAsDouble());
        assertEquals(5, grid.at(2, SMALL).numTrees());
        assertEquals(50, grid.at(2, SMALL).numBurnIn());
        CrossValidation cv = Bart.kFoldCv(regression.data, regression.response, SMALL, grid, 4, RUN);
        assertEquals(60, cv.predictions().rows());
        assertEquals(4, cv.predictions().columns());
        assertEquals(Arrays.stream(cv.errors()).min().getAsDouble(), cv.errors()[cv.best()]);
        double sum = 0;
        for (int i = 0; i < 60; i++) {
            sum += Math.pow(cv.predictions().get(i, 1) - regression.response.values()[i], 2);
        }
        assertEquals(Math.sqrt(sum / 60), cv.errors()[1], 1e-12);
        CrossValidation again = Bart.kFoldCv(regression.data, regression.response, SMALL, grid, 4, RunOptions.threads(1));
        assertArrayEquals(cv.predictions().toArray(), again.predictions().toArray());

        int[] folds = new int[60];
        for (int i = 0; i < 60; i++) {
            folds[i] = i % 3; // folds from 0
        }
        CrossValidation given = Bart.kFoldCv(classification.data, classification.response, classification.options,
                Grid.builder().q(0.9).nu(3).alpha(0.9, 0.95).build(), folds, RUN);
        assertTrue(given.errors()[0] < 0.5 && given.errors()[1] < 0.5);
        assertThrows(IllegalArgumentException.class,
                () -> Bart.kFoldCv(regression.data, regression.response, SMALL, grid, new int[] {1, 2}, RUN));
        int[] fromOne = new int[60];
        for (int i = 0; i < 60; i++) {
            fromOne[i] = -1 + i % 3; // -1 is no fold
        }
        assertThrows(IllegalArgumentException.class,
                () -> Bart.kFoldCv(regression.data, regression.response, SMALL, grid, fromOne, RUN));
        assertThrows(IllegalArgumentException.class, () -> Bart.kFoldCv(regression.data, regression.response, SMALL, grid, 1, RUN));
    }

    @Test
    void concatenatedGrids() {
        // the points of grids made one are those of one grid with the same points, in their order, with the same predictions
        Grid one = Grid.builder().nu(3).q(0.9, 0.99).numTrees(5).build();
        Grid two = Grid.concat(Grid.builder().nu(3).q(0.9).numTrees(5).build(), Grid.builder().nu(3).q(0.99).numTrees(5).build());
        assertEquals(2, two.size());
        assertEquals(0.99, two.at(1, SMALL).q());
        CrossValidation a = Bart.kFoldCv(regression.data, regression.response, SMALL, one, 4, RUN);
        CrossValidation b = Bart.kFoldCv(regression.data, regression.response, SMALL, two, 4, RUN);
        assertArrayEquals(a.predictions().toArray(), b.predictions().toArray());
        // pairs that no product of values has
        Grid pairs = Grid.concat(Grid.builder().nu(3).q(0.9).build(), Grid.builder().nu(10).q(0.75).build());
        assertEquals(10, pairs.at(1, SMALL).nu());
        assertEquals(0.75, pairs.at(1, SMALL).q());
        assertThrows(IllegalArgumentException.class, () -> Grid.concat(Grid.builder().k(2).build(), Grid.builder().nu(3).build()));
        assertThrows(IllegalArgumentException.class, Grid::concat);

        Matrix m = Matrix.of(new double[] {1, 2, 3}, new double[] {4, 5, 6});
        assertEquals(2, m.rows());
        assertEquals(6, m.get(1, 2));
        assertArrayEquals(new double[] {3, 6}, m.column(2));
        assertThrows(IllegalArgumentException.class, () -> Matrix.of(new double[] {1}, new double[] {1, 2}));
    }

    @Test
    void permutationTest() {
        PermutationTest useful = Bart.covImportanceTest(regression.data, regression.response, SMALL, List.of("x1", "x2"), 19, RUN);
        assertEquals(1.0 / 20, useful.pValue(), 1e-12);
        assertEquals(19, useful.permutedFits().length);
        assertTrue(useful.fit() > 0.8);
        assertTrue(Arrays.stream(useful.permutedFits()).allMatch(f -> f < useful.fit()));
        PermutationTest all = Bart.covImportanceTest(regression.data, regression.response, SMALL, List.of(), 4, RUN);
        assertEquals(0.2, all.pValue(), 1e-12);
        assertThrows(IllegalArgumentException.class,
                () -> Bart.covImportanceTest(regression.data, regression.response, SMALL, List.of("x9"), 4, RUN));
        assertThrows(IllegalArgumentException.class, () -> Bart.covImportanceTest(regression.data, regression.response, SMALL, List.of(), 0, RUN));
    }

    @Test
    void variableSelection() {
        // one predictor that matters and one that does not, as in the test of the C interface
        Random random = new Random(1);
        double[] signal = random.doubles(200).toArray();
        double[] noise = random.doubles(200).toArray();
        double[] y = Arrays.stream(signal).map(v -> 5 * v + 0.1 * random.nextGaussian()).toArray();
        DataTable data = DataTable.builder().numbers("noise", noise).numbers("signal", signal).build();
        SelectionOptions settings = new SelectionOptions(2, 19, 10, 0.05);
        // the procedure, not the prior, is tested: with the sparse prior (the default since 2.3.0) the inclusion proportions follow the prior's
        // concentration, so the test of the C interface turns it off too
        BartOptions plain = SMALL.toBuilder().sparse(false).build();
        VariableSelection s = Bart.varSelectionByPermute(data, Response.numeric(y), plain, settings, RUN);
        assertEquals(List.of("noise", "signal"), s.featureNames());
        assertEquals(1, Arrays.stream(s.inclusion()).sum(), 1e-12);
        assertTrue(s.inclusion()[1] > s.inclusion()[0]);
        assertEquals(List.of("signal"), s.local(), s.toString());
        assertTrue(s.local().containsAll(s.globalMax()) && s.featureNames().containsAll(s.globalSe()));
        VariableSelection again = Bart.varSelectionByPermute(data, Response.numeric(y), plain, settings, RUN);
        assertArrayEquals(s.inclusion(), again.inclusion());
        assertEquals(model.featureNames(),
                Bart.varSelectionByPermute(regression.data, regression.response, SMALL, new SelectionOptions(1, 2, 5, 0.05), RUN).featureNames());
        assertThrows(IllegalArgumentException.class,
                () -> Bart.varSelectionByPermute(regression.data, regression.response, SMALL, new SelectionOptions(2, 19, 10, 2), RUN));
    }

    @Test
    void wrongArguments() {
        assertMessage("num_trees",
                assertThrows(IllegalArgumentException.class, () -> Bart.bartMachine(regression.data, regression.response, SMALL.toBuilder().numTrees(0).build())));
        assertMessage("use_missing_data",
                assertThrows(IllegalArgumentException.class, () -> Bart.bartMachine(classification.data, classification.response, SMALL)));
        assertMessage("without use_missing_data", assertThrows(IllegalArgumentException.class, () -> model.predict(classification.data)));
        assertMessage("3 values, the data 60 rows", assertThrows(IllegalArgumentException.class,
                () -> Bart.bartMachine(regression.data, Response.numeric(new double[] {1, 2, 3}), SMALL)));
        assertMessage("missing or infinite", assertThrows(IllegalArgumentException.class,
                () -> Bart.bartMachine(DataTable.ofRows(new double[][] {{1}, {2}}), Response.numeric(new double[] {1, Double.NaN}), SMALL)));
        assertMessage("2 weights", assertThrows(IllegalArgumentException.class,
                () -> Bart.bartMachine(regression.data, regression.response, SMALL.toBuilder().covPriorVec(1, 2).build())));
        assertMessage("has no levels", assertThrows(IllegalArgumentException.class, () -> Bart.bartMachine(
                DataTable.builder().factor("f", new String[] {null, null}).build(), Response.numeric(new double[] {1, 2}), SMALL)));
        assertThrows(IllegalArgumentException.class, () -> RunOptions.threads(0));
        assertThrows(IllegalArgumentException.class, () -> model.predict(regression.data, 0));
        assertThrows(IllegalArgumentException.class, () -> DataTable.builder().build());
        assertThrows(IllegalArgumentException.class, () -> DataTable.builder().numbers("a", new double[2]).numbers("b", new double[3]));
        assertThrows(IllegalArgumentException.class, () -> DataTable.builder().numbers("a", new double[2]).numbers("a", new double[2]));
        assertThrows(IllegalArgumentException.class, () -> DataTable.builder().numbers("a\0b", new double[2]));
        assertThrows(IllegalArgumentException.class, () -> DataTable.builder().factor("a", List.of("x"), List.of("y")));
        assertThrows(IllegalArgumentException.class, () -> DataTable.ofRows(new double[][] {{1, 2}, {3}}));
    }

    @Test
    void damagedAndMissingFiles(@TempDir Path directory) {
        byte[] bytes = model.toBytes();
        assertThrows(IllegalArgumentException.class, () -> BartModel.fromBytes(Arrays.copyOf(bytes, bytes.length - 1)));
        assertMessage("not a file of a bartMachine model", assertThrows(IllegalArgumentException.class, () -> BartModel.fromBytes(new byte[0])));
        assertThrows(IOException.class, () -> Bart.bartMachineLoad(directory.resolve("none.bart")));
        assertThrows(IOException.class, () -> model.bartMachineSave(directory.resolve("none").resolve("model.bart")));
    }

    @Test
    void progressIsToldAndStops() {
        List<Double> shares = Collections.synchronizedList(new ArrayList<>());
        Thread caller = Thread.currentThread();
        Bart.bartMachine(regression.data, regression.response, SMALL, RUN.withProgress(share -> {
            assertSame(caller, Thread.currentThread());
            return shares.add(share);
        })).close();
        assertFalse(shares.isEmpty());
        assertTrue(shares.stream().allMatch(s -> s >= 0 && s <= 1));
        assertThrows(BartInterruptedException.class,
                () -> Bart.bartMachine(regression.data, regression.response, longFit(), RUN.withProgress(share -> false)));
        // an exception does not end the JVM but comes out
        IllegalStateException mine = new IllegalStateException("mine");
        assertSame(mine, assertThrows(IllegalStateException.class, () -> Bart.bartMachine(regression.data, regression.response, longFit(), RUN.withProgress(share -> {
            throw mine;
        }))));
        // the engine can be used from a progress function
        Bart.bartMachine(regression.data, regression.response, SMALL, RUN.withProgress(share -> model.predict(regression.data).length == 60)).close();
        assertThrows(BartInterruptedException.class, () -> Bart.kFoldCv(regression.data, regression.response, SMALL,
                Grid.builder().k(1, 2, 3).build(), 5, RUN.withProgress(share -> false)));
    }

    @Test
    void interruptingTheThreadStopsAnyCall() throws Exception {
        Throwable[] thrown = new Throwable[2];
        Thread thread = new Thread(() -> {
            thrown[0] = assertThrows(BartInterruptedException.class, () -> Bart.bartMachine(regression.data, regression.response, longFit(), RUN));
            assertTrue(Thread.currentThread().isInterrupted());
            thrown[1] = assertThrows(BartInterruptedException.class, () -> model.predict(regression.data));
            Thread.interrupted();
            model.predict(regression.data);
        });
        thread.start();
        Thread.sleep(300);
        assertTrue(thread.isAlive());
        long start = System.nanoTime();
        thread.interrupt();
        thread.join(20_000);
        assertFalse(thread.isAlive());
        assertTrue(System.nanoTime() - start < 5e9);
        assertTrue(thrown[0] != null && thrown[1] != null);

        ExecutorService pool = Executors.newSingleThreadExecutor();
        Future<BartModel> future = pool.submit(() -> Bart.bartMachine(regression.data, regression.response, longFit(), RUN));
        Thread.sleep(200);
        assertTrue(future.cancel(true));
        pool.shutdown();
        assertTrue(pool.awaitTermination(20, TimeUnit.SECONDS));
    }

    @Test
    void aVirtualThreadWorksToo() throws Exception {
        double[][] out = new double[1][];
        Thread t = Thread.ofVirtual().start(() -> out[0] = model.predict(regression.data));
        t.join();
        assertArrayEquals(model.predict(regression.data), out[0]);
    }

    @Test
    void aClosedModelIsRefused() {
        BartModel m = BartModel.fromBytes(model.toBytes());
        m.close();
        m.close();
        assertMessage("closed", assertThrows(IllegalStateException.class, () -> m.predict(regression.data)));
        assertThrows(IllegalStateException.class, m::toBytes);
        assertThrows(IllegalStateException.class, m::getSigsqs);
        assertEquals(100, m.numDraws());
    }

    @Test
    void closingWhileOthersPredictIsSafe() throws Exception {
        double[] expected = model.predict(regression.data);
        for (int round = 0; round < 20; round++) {
            BartModel m = BartModel.fromBytes(model.toBytes());
            List<Thread> threads = new ArrayList<>();
            List<Throwable> wrong = Collections.synchronizedList(new ArrayList<>());
            for (int t = 0; t < 4; t++) {
                threads.add(Thread.ofPlatform().start(() -> {
                    try {
                        while (true) {
                            assertArrayEquals(expected, m.predict(regression.data, 1));
                        }
                    } catch (IllegalStateException e) {
                        // closed
                    } catch (Throwable e) {
                        wrong.add(e);
                    }
                }));
            }
            Thread.sleep(5);
            m.close();
            for (Thread t : threads) {
                t.join();
            }
            assertEquals(List.of(), wrong);
        }
    }

    /** Models that nobody closes are freed: their memory would be about 5 GB. */
    @Test
    void theGarbageCollectorFreesModels() throws Exception {
        Random random = new Random(1);
        double[] x = random.doubles(200).toArray();
        BartOptions o = SMALL.toBuilder().numTrees(50).numSamples(1000).numBurnIn(10).build();
        byte[] bytes;
        int copies;
        try (BartModel m = Bart.bartMachine(DataTable.builder().numbers("x", x).build(), Response.numeric(x), o, RUN)) {
            bytes = m.toBytes();
            copies = (int) (5_000_000_000L / m.toBytes(1).length); // a file of version 1 is about as large as the model in memory; version 2 is a third
        }
        long most = 0;
        for (int i = 0; i < copies; i++) {
            BartModel.fromBytes(bytes);
            if (i % 50 == 0) {
                System.gc();
                Thread.sleep(5);
                Path status = Path.of("/proc/self/status");
                if (Files.exists(status)) {
                    most = Math.max(most, Files.readAllLines(status).stream().filter(l -> l.startsWith("VmRSS"))
                            .mapToLong(l -> Long.parseLong(l.replaceAll("\\D", ""))).sum());
                }
            }
        }
        assertTrue(most < 3_000_000, most + " kB");
    }
}
