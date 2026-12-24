package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.imageio.ImageIO;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.io.TempDir;

/** Every plot of the R package, and the numbers behind them. */
@Timeout(120)
class PlotsTest {
    private static final RunOptions RUN = RunOptions.threads(1);
    private static Reference regression;
    private static Reference classification;
    private static BartModel model;
    private static BartModel classifier;
    private static double[] y;

    @BeforeAll
    static void fit() throws IOException {
        regression = new Reference("regression");
        classification = new Reference("classification");
        model = regression.fit(1);
        classifier = classification.fit(1);
        y = regression.response.values();
    }

    @AfterAll
    static void close() {
        model.close();
        classifier.close();
    }

    /** That a figure is one: a PNG file that Java reads, pixels with something drawn on them, and a description with the title. */
    static void check(Figure figure, String inTheDescription) throws IOException {
        try (figure) {
            byte[] png = figure.png(400, 300, 1);
            assertArrayEquals(new byte[] {(byte) 0x89, 'P', 'N', 'G', '\r', '\n', 0x1a, '\n'}, Arrays.copyOf(png, 8));
            BufferedImage read = ImageIO.read(new ByteArrayInputStream(png));
            assertEquals(400, read.getWidth());
            assertEquals(300, read.getHeight());
            BartImage image = figure.render(400, 300, 1);
            assertEquals(400 * 300 * 4, image.rgba().length);
            BufferedImage own = figure.toBufferedImage(400, 300);
            long colors = 0;
            for (int px = 0; px < 400; px++) {
                for (int py = 0; py < 300; py++) {
                    assertEquals(read.getRGB(px, py), own.getRGB(px, py));
                    colors += own.getRGB(px, py) != own.getRGB(0, 0) ? 1 : 0;
                }
            }
            assertTrue(colors > 1000, colors + " pixels differ from the corner");
            assertNotEquals(image.rgba().length, figure.render(200, 150, 2).rgba().length);
            String json = figure.json();
            assertTrue(json.startsWith("{\"panels\"") && json.endsWith("}"), json.substring(0, 40));
            assertTrue(json.contains(inTheDescription), json);
        }
    }

    @Test
    void everyPlotOfAModel() throws IOException {
        double[] fitted = model.predict(regression.data);
        double[] residuals = fitted.clone();
        Arrays.setAll(residuals, i -> y[i] - fitted[i]);
        check(Plots.checkAssumptionErrorNormality(residuals), "p-val");
        check(Plots.checkAssumptionHomoskedasticity(fitted, residuals, true), "Fitted Values");
        check(Plots.checkAssumptionHomoskedasticity(y, new double[60], false), "\"layers\"");
        ConvergencePlots plots = Plots.plotConvergenceDiagnostics(model);
        check(plots.sigsqs(), "points");
        for (Figure figure : List.of(plots.mhAcceptance(), plots.numNodes(), plots.treeDepths())) {
            check(figure, "\"layers\"");
        }
        ConvergencePlots ofClasses = Plots.plotConvergenceDiagnostics(classifier);
        assertNull(ofClasses.sigsqs());
        check(ofClasses.mhAcceptance(), "\"layers\"");
        ConvergencePlots one = Plots.plotConvergenceDiagnostics(model, "num_nodes");
        assertTrue(one.sigsqs() == null && one.mhAcceptance() == null && one.treeDepths() == null);
        check(one.numNodes(), "\"layers\"");
        assertThrows(IllegalArgumentException.class, () -> Plots.plotConvergenceDiagnostics(model, "nodes"));
        for (Plots.IntervalKind kind : Plots.IntervalKind.values()) {
            check(Plots.plotYVsYhat(model, regression.data, y, kind, 0.9), "\"layers\"");
        }
        check(Plots.sigsqsHistogram(model, 0.95, false), "bars");
        check(Plots.sigsqsHistogram(model, 0.95, true), "bars");
        check(model.pdPlot(regression.data, "x1", new double[] {0.1, 0.3, 0.5, 0.7, 0.9}).figure(), "x1");
        check(classifier.pdPlot(classification.data, "x2", new double[] {0.2, 0.8}, 0.9, true, 1).figure(), "x2");
        assertNull(model.pdPlot(regression.data, "x1", new double[] {0.1}, 0.95, false, 1).figure());
    }

    @Test
    void everyPlotOfManyModels() throws IOException {
        BartOptions small = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(1).build();
        VariableImportance importance = Bart.investigateVarImportance(regression.data, regression.response, small, 3, 10, CountType.SPLITS, RUN);
        assertEquals(model.featureNames(), importance.featureNames());
        assertEquals(3, importance.inclusion().rows());
        assertEquals(1, Arrays.stream(importance.inclusion().row(1)).sum(), 1e-12);
        assertEquals(importance.inclusion().get(0, 0) / 3 + importance.inclusion().get(1, 0) / 3 + importance.inclusion().get(2, 0) / 3,
                importance.mean()[0], 1e-15);
        assertTrue(importance.sd()[0] > 0);
        check(Plots.investigateVarImportance(importance, 0), "x1");
        check(Plots.investigateVarImportance(Bart.investigateVarImportance(regression.data, regression.response, small, 1, CountType.TREES, RUN), 3), "x1");

        Interactions interactions = Bart.interactionInvestigator(regression.data, regression.response, small, 3, 10, RUN);
        assertEquals(5, interactions.mean().rows());
        assertTrue(interactions.mean().get(0, 1) > 0 && Double.isNaN(interactions.mean().get(1, 0)));
        check(Plots.interactionInvestigator(interactions, 6), "x1 x x2");
        check(Plots.interactionInvestigator(interactions, 0), "x1 x x2");

        int[] treeCounts = {2, 10, 20};
        Matrix errors = Bart.rmseByNumTrees(regression.data, regression.response, small, treeCounts, 2, false, 0.2, RUN);
        assertEquals(2, errors.rows());
        assertEquals(3, errors.columns());
        assertTrue(Arrays.stream(errors.toArray()).allMatch(e -> e > 0 && e < 10));
        check(Plots.rmseByNumTrees(treeCounts, errors, false), "\"layers\"");
        check(Plots.rmseByNumTrees(treeCounts, Bart.rmseByNumTrees(regression.data, regression.response, small, treeCounts, 2, true, 0.2, RUN), true),
                "\"layers\"");
        assertThrows(IllegalArgumentException.class,
                () -> Bart.rmseByNumTrees(classification.data, classification.response, classification.options, treeCounts, 2, true, 0.2, RUN));

        // R's defaults: 20 trees whatever the options say; 9 numbers of trees, 4 replicates, 30% held out
        assertArrayEquals(Bart.investigateVarImportance(regression.data, regression.response, small, 2, 20, CountType.SPLITS, RUN).inclusion().toArray(),
                Bart.investigateVarImportance(regression.data, regression.response, small, 2, RUN).inclusion().toArray());
        assertArrayEquals(Bart.interactionInvestigator(regression.data, regression.response, small, 2, 20, RUN).mean().toArray(),
                Bart.interactionInvestigator(regression.data, regression.response, small, 2, RUN).mean().toArray());
        assertArrayEquals(Bart.rmseByNumTrees(regression.data, regression.response, small, new int[] {5, 10, 20, 30, 40, 50, 100, 150, 200}, 4, false, 0.3, RUN)
                .toArray(), Bart.rmseByNumTrees(regression.data, regression.response, small, RUN).toArray());

        PermutationTest test = Bart.covImportanceTest(regression.data, regression.response, small, List.of("x1"), 9, RUN);
        check(Plots.covImportanceTest(test, false, 60, "a test of x1"), "a test of x1");

        VariableSelection selection = Bart.varSelectionByPermute(regression.data, regression.response, small, new SelectionOptions(2, 19, 10, 0.05), RUN);
        assertEquals(5, selection.localCutoffs().length);
        for (int j = 0; j < 5; j++) {
            String feature = selection.featureNames().get(j);
            assertEquals(selection.local().contains(feature), selection.inclusion()[j] > selection.localCutoffs()[j]);
            assertEquals(selection.globalSe().contains(feature), selection.inclusion()[j] > selection.globalSeCutoffs()[j]);
            assertEquals(selection.globalMax().contains(feature), selection.inclusion()[j] > selection.globalMaxCutoff());
        }
        try (Figure figure = Plots.varSelectionByPermute(selection, 0)) {
            assertEquals(2, figure.json().split("\"layers\"", -1).length - 1, "a panel for the local and one for the global rules");
        }
        check(Plots.varSelectionByPermute(selection, 3), "x2");
    }

    @Test
    void theRecordOfTheSampler() throws IOException {
        assertEquals(2, model.numChains());
        assertEquals(50, model.numBurnIn());
        assertEquals(100, model.numIterations());
        Matrix sigsqs = model.sigsqRecord();
        assertEquals(101, sigsqs.rows());
        assertEquals(2, sigsqs.columns());
        // without thinning, the kept draw g of a chain is row numBurnIn + g of its record
        double[] kept = model.getSigsqs();
        assertArrayEquals(Arrays.copyOfRange(kept, 0, 50), Arrays.copyOfRange(sigsqs.column(0), 50, 100));
        assertArrayEquals(Arrays.copyOfRange(kept, 50, 100), Arrays.copyOfRange(sigsqs.column(1), 50, 100));
        Matrix accepted = model.acceptanceRecord();
        assertEquals(101, accepted.rows());
        assertEquals(0, accepted.get(0, 0));
        assertTrue(Arrays.stream(accepted.toArray()).allMatch(a -> a >= 0 && a <= 1));
        assertTrue(Arrays.stream(accepted.toArray()).sum() > 0);

        int[][] depths = model.treeDepths();
        int[][] nodes = model.treeNumNodes();
        assertEquals(100, depths.length);
        assertEquals(10, depths[0].length);
        long splits = 0;
        for (int g = 0; g < 100; g++) {
            for (int t = 0; t < 10; t++) {
                assertTrue(nodes[g][t] % 2 == 1 && depths[g][t] <= (nodes[g][t] - 1) / 2 && (depths[g][t] > 0) == (nodes[g][t] > 1));
                splits += (nodes[g][t] - 1) / 2;
            }
        }
        assertEquals(Arrays.stream(model.getVarCountsOverChain()).flatMapToInt(Arrays::stream).sum(), splits);

        // a file does not hold the record, and the plots of it say so
        try (BartModel loaded = (BartModel) Bart.bartMachineLoad(regression.directory.resolve("model.bart"))) {
            assertEquals(0, loaded.numIterations());
            assertThrows(IllegalArgumentException.class, loaded::sigsqRecord);
            assertThrows(IllegalArgumentException.class, () -> Plots.plotConvergenceDiagnostics(loaded, "sigsqs"));
            assertThrows(IllegalArgumentException.class, () -> Plots.plotConvergenceDiagnostics(loaded, "mh_acceptance"));
            assertThrows(IllegalArgumentException.class, () -> Plots.plotConvergenceDiagnostics(loaded));
            check(Plots.plotConvergenceDiagnostics(loaded, "num_nodes", "tree_depths").treeDepths(), "\"layers\"");
            check(Plots.sigsqsHistogram(loaded, 0.95, false), "bars");
        }
    }

    @Test
    void shapiroWilkIsRs() {
        // sprintf("%.17g", ...) of shapiro.test(c(2.1, 3.4, 1.9, 5.6, 4.4, 3.8, 2.7, 6.1, 4.9, 3.3)) in R (r90668, October 2026)
        ShapiroWilk test = Bart.shapiroWilk(new double[] {2.1, 3.4, 1.9, 5.6, 4.4, 3.8, 2.7, 6.1, 4.9, 3.3});
        assertEquals(0.96086375635328003, test.w(), 1e-12);
        assertEquals(0.79567565858813083, test.pValue(), 1e-9);
        assertThrows(IllegalArgumentException.class, () -> Bart.shapiroWilk(new double[] {1, 2}));
    }

    @Test
    void featureNamesWithoutAModel() {
        assertEquals(model.featureNames(), Bart.featureNames(regression.data, regression.options, false));
        assertEquals(classifier.featureNames(), Bart.featureNames(classification.data, classification.options, true));
    }

    @Test
    void figuresAreFilesAndCloseOnce(@TempDir Path directory) throws IOException {
        Figure figure = Plots.plotConvergenceDiagnostics(model, "tree_depths").treeDepths();
        Path file = directory.resolve("depths.png");
        figure.savePng(file, 320, 240);
        assertEquals(320, ImageIO.read(file.toFile()).getWidth());
        assertTrue(Files.size(file) > 320 * 240);
        assertThrows(IllegalArgumentException.class, () -> figure.render(0, 10, 1));
        figure.close();
        figure.close();
        assertThrows(IllegalStateException.class, () -> figure.png(10, 10, 1));
        assertThrows(IllegalStateException.class, figure::json);
        assertThrows(IllegalArgumentException.class, () -> Plots.checkAssumptionHomoskedasticity(new double[3], new double[2], true));
        assertThrows(IllegalArgumentException.class, () -> Plots.checkAssumptionErrorNormality(new double[0]));
    }

    /** The pictures of trees in the working directory, sorted. */
    private static List<Path> illustrations() throws IOException {
        try (var files = Files.list(Path.of(""))) {
            return files.filter(f -> f.getFileName().toString().startsWith("BART_sample_")).sorted().toList();
        }
    }

    /** Deletes the pictures and says how many there were. */
    private static int cleared() throws IOException {
        List<Path> found = illustrations();
        for (Path file : found) {
            Files.delete(file);
        }
        return found.size();
    }

    @Test
    void treesAreDrawnToFiles() throws IOException {
        cleared();
        BartOptions options = BartOptions.builder().numTrees(3).numBurnIn(50).numSamples(4).numChains(1).seed(5).build();
        List<int[]> sizes = Files.readAllLines(Reference.DIRECTORY.resolve("illustrations").resolve("layouts.txt")).stream()
                .filter(line -> line.startsWith("size\tsmall\t")).map(line -> line.split("\t")).map(f -> new int[] {Integer.parseInt(f[3]), Integer.parseInt(f[4])}).toList();
        assertEquals(4, sizes.size());
        byte[] plain;
        try (BartModel m = Bart.bartMachine(regression.data, regression.response, options, RUN)) {
            plain = m.toBytes();
        }
        assertEquals(List.of(), illustrations());
        RunOptions drawing = RUN.withPrintTreeIllustrations(true);
        try {
            String[] said = StudiesTest.printed(() -> {
                try (BartModel m = Bart.bartMachine(regression.data, regression.response, options, drawing.withVerbose(true))) {
                    assertArrayEquals(plain, m.toBytes());
                }
            });
            assertTrue(said[0].endsWith("printing the illustrations of the trees of 4 posterior samples, which is slow...\n"), said[0]);
            List<Path> files = illustrations();
            assertEquals(List.of("BART_sample_00001.png", "BART_sample_00002.png", "BART_sample_00003.png", "BART_sample_00004.png"),
                    files.stream().map(Path::toString).toList());
            for (int g = 0; g < 4; g++) {
                BufferedImage picture = ImageIO.read(files.get(g).toFile());
                assertArrayEquals(sizes.get(g), new int[] {picture.getWidth(), picture.getHeight()});
            }
            assertEquals(4, cleared());
            BartOptions few = BartOptions.builder().numTrees(2).numBurnIn(5).numSamples(2).numChains(1).seed(1).build();
            Bart.bartMachineExtended(regression.data, regression.response, few, ExtendedOptions.builder().heteroskedastic(true).build(), drawing).close();
            assertEquals(2, cleared());
            String[] thirds = Arrays.stream(y).mapToObj(v -> v < 5 ? "a" : v < 9 ? "b" : "c").toArray(String[]::new);
            Bart.bartMachineOrdinal(regression.data, thirds, List.of("a", "b", "c"), few, ExtendedOptions.defaults(), drawing).close();
            assertEquals(2, cleared());
            Bart.bartMachineCV(regression.data, regression.response, few, CvOptions.builder().numTreesCvs(2).kCvs(2).kFolds(2).build(), drawing).model().close();
            assertEquals(2, cleared());
            Bart.bartMachineCV(regression.data, thirds, List.of("a", "b", "c"), few, ExtendedOptions.defaults(),
                    CvOptions.builder().numTreesCvs(2).kCvs(2).kFolds(2).build(), drawing).model().close();
            assertEquals(2, cleared());
            // with a response transform, by bartMachineExtended() and by the cross-validation: once
            double lowest = Arrays.stream(y).min().getAsDouble();
            Response positive = Response.numeric(Arrays.stream(y).map(v -> v - lowest + 1).toArray());
            BartOptions ofLog = options.toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build();
            Bart.bartMachineExtended(regression.data, positive, ofLog, ExtendedOptions.defaults(), drawing).close();
            List<String> found = new java.util.ArrayList<>();
            for (Path file : illustrations()) {
                BufferedImage picture = ImageIO.read(file.toFile());
                found.add(picture.getWidth() + "\t" + picture.getHeight());
            }
            assertEquals(Files.readAllLines(Reference.DIRECTORY.resolve("illustrations").resolve("layouts.txt")).stream()
                    .filter(line -> line.startsWith("size\tsmall_log\t")).map(line -> line.split("\t")).map(f -> f[3] + "\t" + f[4]).toList(), found);
            assertEquals(4, cleared());
            String[] saidOfLog = StudiesTest.printed(() -> Bart.bartMachineExtendedCV(regression.data, positive,
                    few.toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build(), CvOptions.builder().numTreesCvs(2).kCvs(2).kFolds(2).build(),
                    drawing.withVerbose(true)).model().close());
            assertEquals(2, saidOfLog[0].split("printing the illustrations of the trees of 2 posterior samples", -1).length, saidOfLog[0]);
            assertEquals(2, cleared());
            assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineClasses(regression.data, Response.classes(thirds), few, drawing));
            assertThrows(IllegalArgumentException.class,
                    () -> Bart.bartMachineHurdle(regression.data, Arrays.stream(y).map(Math::abs).toArray(), few, WrapperOptions.defaults(), drawing));
            assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineArr(regression.data, regression.response, few, 2, drawing));
            assertEquals(List.of(), illustrations());
        } finally {
            cleared();
        }
    }

    /** The figures of the gallery in the scratch space of the session, for a look at them; not a part of the package. */
    @Test
    void writeAGallery() throws IOException {
        String to = System.getenv("BARTMACHINE_GALLERY");
        if (to == null) {
            return;
        }
        Map<String, Figure> figures = new LinkedHashMap<>();
        figures.put("y_vs_yhat", Plots.plotYVsYhat(model, regression.data, y, Plots.IntervalKind.PREDICTION, 0.95));
        figures.put("sigsqs", Plots.plotConvergenceDiagnostics(model, "sigsqs").sigsqs());
        figures.put("partial_dependence", model.pdPlot(regression.data, "x1", new double[] {0.1, 0.3, 0.5, 0.7, 0.9}).figure());
        List<String> written = new ArrayList<>();
        for (Map.Entry<String, Figure> f : figures.entrySet()) {
            try (Figure figure = f.getValue()) {
                Path file = Path.of(to, f.getKey() + ".png");
                figure.savePng(file, 800, 600);
                written.add(file.toString());
            }
        }
        assertEquals(3, written.size());
    }
}
