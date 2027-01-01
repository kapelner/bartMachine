package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.function.UnaryOperator;
import org.junit.jupiter.api.Test;

/** Models that are built in the background: the methods with NoWait and {@link BartMachineBuild}. */
class BackgroundTest {
    /** Far more samples than any test waits for. */
    private static final int LONG = 2_000_000;
    private static final int N = 120;
    private static final RunOptions TWO = RunOptions.threads(2);
    private static final double[] A = parts(0.6180339887);
    private static final double[] B = parts(0.7548776662);
    private static final double[] Y = responses();
    private static final DataTable X = DataTable.builder().numbers("a", A).numbers("b", B).build();
    private static final ExtendedOptions NONE = ExtendedOptions.builder().build();
    private static final List<String> LEVELS = List.of("low", "mid", "high");

    private static double[] parts(double by) {
        double[] out = new double[N];
        for (int i = 0; i < N; i++) {
            out[i] = (i + 1) * by % 1;
        }
        return out;
    }

    private static double[] responses() {
        double[] noise = parts(0.5698402910);
        double[] out = new double[N];
        for (int i = 0; i < N; i++) {
            out[i] = 1 + 5 * A[i] + noise[i];
        }
        return out;
    }

    private static BartOptions options(UnaryOperator<BartOptions.Builder> change) {
        return change.apply(BartOptions.builder().numTrees(10).numBurnIn(20).numSamples(40).numChains(2).seed(3)).build();
    }

    private static BartOptions options() {
        return options(o -> o);
    }

    private static BuildProgress untilSamples(BartMachineBuild<?> build) throws InterruptedException {
        long end = System.nanoTime() + 60_000_000_000L;
        BuildProgress now = build.bartMachineProgress(false);
        while (now.numSamplesCompleted() < 5 && System.nanoTime() < end) {
            Thread.sleep(10);
            now = build.bartMachineProgress(false);
        }
        return now;
    }

    private static String[] labels(Function<Double, String> of) {
        String[] out = new String[N];
        for (int i = 0; i < N; i++) {
            out[i] = of.apply(Y[i]);
        }
        return out;
    }

    @Test
    void theModelIsThatOfAFitThatWaits() {
        for (BartOptions o : List.of(options(), options(b -> b.thin(2)))) {
            try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, Response.numeric(Y), o, TWO); BartModel model = build.bartMachineWait();
                    BartModel waited = Bart.bartMachine(X, Response.numeric(Y), o, TWO)) {
                assertArrayEquals(waited.toBytes(), model.toBytes());
                assertSame(model, build.bartMachineWait());
                BuildProgress now = build.bartMachineProgress();
                assertTrue(now.done() && !now.stopped() && !now.failed() && now.timeRemainingEstimate().isEmpty());
                assertEquals(1, now.progress());
                assertEquals(40, now.numSamplesCompleted());
            }
        }
        Response classes = Response.classes(labels(v -> v > 4 ? "high" : "low"));
        try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, classes, options(), TWO); BartModel model = build.bartMachineWait();
                BartModel waited = Bart.bartMachine(X, classes, options(), TWO)) {
            assertArrayEquals(waited.toBytes(), model.toBytes());
        }
        boolean[] censored = new boolean[N];
        for (int i = 0; i < N; i++) {
            censored[i] = Y[i] > 5;
        }
        record Case(BartOptions options, ExtendedOptions parts) {}
        for (Case c : List.of(new Case(options(), ExtendedOptions.builder().heteroskedastic(true).build()), new Case(options(), ExtendedOptions.builder().linearCovariates("b").build()),
                new Case(options(), ExtendedOptions.builder().censored(censored).build()), new Case(options(b -> b.quantile(0.8)), NONE),
                new Case(options(b -> b.nonparametricErrors(true)), NONE), new Case(options(b -> b.responseTransform(BartOptions.ResponseTransform.LOG)), NONE))) {
            try (BartMachineBuild<ExtendedModel> build = Bart.bartMachineExtendedNoWait(X, Response.numeric(Y), c.options(), c.parts(), TWO);
                    ExtendedModel model = build.bartMachineWait(); ExtendedModel waited = Bart.bartMachineExtended(X, Response.numeric(Y), c.options(), c.parts(), TWO)) {
                assertArrayEquals(waited.toBytes(), model.toBytes());
            }
        }
        String[] ordinal = labels(v -> v < 3 ? "low" : v < 5 ? "mid" : "high");
        try (BartMachineBuild<ExtendedModel> build = Bart.bartMachineOrdinalNoWait(X, ordinal, LEVELS, options(), NONE, TWO); ExtendedModel model = build.bartMachineWait();
                ExtendedModel waited = Bart.bartMachineOrdinal(X, ordinal, LEVELS, options(), NONE, TWO)) {
            assertArrayEquals(waited.toBytes(), model.toBytes());
        }
    }

    @Test
    void aStoppedModelIsThatOfAShorterRun() throws InterruptedException {
        for (int thin : new int[] {1, 3}) {
            try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, Response.numeric(Y), options(b -> b.thin(thin).numChains(1).numSamples(LONG)), TWO)) {
                BuildProgress now = untilSamples(build);
                assertTrue(!now.done() && !now.stopped() && now.progress() > 0 && now.progress() < 1 && now.timeRemainingEstimate().getAsDouble() > 0);
                assertEquals(1, now.iterations().length);
                assertEquals(LONG, now.numSamples());
                assertTrue(now.numIterations() > LONG);
                assertTrue(build.toString().contains("draws after the burn-in"), build.toString());
                assertSame(build, build.bartMachineStop());
                try (BartModel model = build.bartMachineWait()) {
                    int samples = model.numDraws();
                    assertTrue(samples >= 5 && samples < LONG);
                    try (BartModel shorter = Bart.bartMachine(X, Response.numeric(Y), options(b -> b.thin(thin).numChains(1).numSamples(samples)), TWO)) {
                        assertArrayEquals(shorter.toBytes(), model.toBytes());
                    }
                }
                assertTrue(build.bartMachineProgress().stopped());
            }
        }
        try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, Response.numeric(Y), options(b -> b.numBurnIn(LONG)), TWO)) {
            build.bartMachineStop();
            String message = assertThrows(BartException.class, build::bartMachineWait).getMessage();
            assertTrue(message.contains("burn-in"), message);
        }
    }

    @Test
    void waitingClosingAndRefusals() throws InterruptedException {
        BartOptions many = options(b -> b.numSamples(LONG));
        BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, Response.numeric(Y), many, TWO);
        Thread.currentThread().interrupt();
        assertThrows(BartInterruptedException.class, build::bartMachineWait);
        Thread.interrupted();
        assertFalse(build.bartMachineProgress().done());
        BartModel[] model = new BartModel[1];
        Thread waiting = new Thread(() -> model[0] = build.bartMachineWait());
        waiting.start();
        untilSamples(build);
        build.bartMachineStop();
        waiting.join();
        build.close();
        assertTrue(model[0].numDraws() >= 1); // it stays
        assertEquals("the build is closed", assertThrows(IllegalStateException.class, build::bartMachineProgress).getMessage());
        for (int i = 0; i < 5; i++) {
            Bart.bartMachineNoWait(X, Response.numeric(Y), many, TWO); // nothing refers to it
        }
        System.gc();
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineNoWait(X, Response.classes(labels(v -> v < 3 ? "low" : v < 5 ? "mid" : "high")), options(), TWO));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineNoWait(X, Response.numeric(Y), options(), TWO.withProgress(share -> true)));
        assertThrows(IllegalArgumentException.class, () -> Bart.bartMachineNoWait(X, Response.numeric(Y), options(b -> b.quantile(0.5)), TWO));
    }

    private static void watched(BartMachineBuild<? extends SavedModel> build, Supplier<SavedModel> fit, boolean ofSigsq) {
        List<BuildProgress> seen = new ArrayList<>();
        try (build) {
            BuildProgress last = build.bartMachineWatch(0.1, seen::add); // the build may have ended before the first look
            assertTrue(last.done() && !last.failed());
            assertEquals(300, last.numSamplesCompleted());
            assertSame(last, seen.get(seen.size() - 1));
            BuildDraws draws = last.draws().orElseThrow();
            assertEquals(2 * (last.numIterations() + 1), draws.chain().length);
            assertEquals(ofSigsq, draws.sigsq() != null);
            assertEquals(1, draws.chain()[0]);
            assertEquals(0, draws.iteration()[0]);
            assertEquals(2, draws.chain()[draws.chain().length - 1]);
            assertEquals(last.numIterations(), draws.iteration()[draws.iteration().length - 1]);
            for (BuildProgress now : seen) {
                assertTrue(now.figure().orElseThrow().json().contains(ofSigsq ? "\"Sigsq by MCMC Iteration\"" : "\"Number of Leaves by MCMC Iteration\""));
            }
            assertEquals('P', last.figure().orElseThrow().png(400, 300, 1)[1]);
            try (SavedModel model = build.bartMachineWait(); SavedModel waited = fit.get()) {
                assertArrayEquals(waited.toBytes(), model.toBytes());
            }
            assertTrue(build.bartMachineWatch(null).done()); // after the end: one look, whatever the delay
        }
    }

    @Test
    void aBuildThatIsWatchedIsThatOfAFit() {
        BartOptions o = options(b -> b.numSamples(300));
        Response classes = Response.classes(labels(v -> v > 4 ? "high" : "low"));
        ExtendedOptions noise = ExtendedOptions.builder().heteroskedastic(true).build();
        String[] ordinal = labels(v -> v < 3 ? "low" : v < 5 ? "mid" : "high");
        watched(Bart.bartMachineNoWait(X, Response.numeric(Y), o, TWO), () -> Bart.bartMachine(X, Response.numeric(Y), o, TWO), true);
        watched(Bart.bartMachineNoWait(X, classes, o, TWO), () -> Bart.bartMachine(X, classes, o, TWO), false);
        watched(Bart.bartMachineExtendedNoWait(X, Response.numeric(Y), o, noise, TWO), () -> Bart.bartMachineExtended(X, Response.numeric(Y), o, noise, TWO), false);
        watched(Bart.bartMachineOrdinalNoWait(X, ordinal, LEVELS, o, NONE, TWO), () -> Bart.bartMachineOrdinal(X, ordinal, LEVELS, o, NONE, TWO), false);
    }

    @Test
    void watchingABuildThatRuns() throws InterruptedException {
        try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, Response.numeric(Y), options(b -> b.numSamples(LONG)), TWO)) {
            untilSamples(build);
            int[] calls = new int[1];
            BuildProgress once = build.bartMachineWatch(null, now -> ++calls[0] > 0);
            assertEquals(1, calls[0]);
            assertTrue(!once.done() && once.convergence().isPresent() && once.draws().orElseThrow().chain().length > 20);
            assertTrue(build.bartMachineProgress().draws().isEmpty() && build.bartMachineProgress().figure().isEmpty());
            build.bartMachineWatch(0.1, now -> ++calls[0] < 4); // false ends the watching
            assertEquals(4, calls[0]);
            assertThrows(IllegalStateException.class, () -> build.bartMachineWatch(now -> {
                throw new IllegalStateException("enough");
            }));
            Thread.currentThread().interrupt();
            assertThrows(BartInterruptedException.class, () -> build.bartMachineWatch(60.0, null));
            Thread.interrupted();
            BuildProgress after = build.bartMachineProgress();
            assertTrue(!after.done() && !after.stopped()); // and not the build
            for (double wrong : new double[] {0, 0.05, -1, Double.NaN, Double.POSITIVE_INFINITY}) {
                assertThrows(IllegalArgumentException.class, () -> build.bartMachineWatch(wrong, null));
            }
        }
        // not the long one: after a stop the convergence is that of all its draws, which takes long
        try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(X, Response.numeric(Y), options(), TWO)) {
            try (BartModel model = build.bartMachineWait()) {
                assertArrayEquals(model.sigsqRecord().toArray(), build.bartMachineWatch(null, null).draws().orElseThrow().sigsq());
            }
        }
        Response three = Response.classes(labels(v -> v < 3 ? "low" : v < 5 ? "mid" : "high"));
        try (BartMachineBuild<MulticlassModel> several = Bart.bartMachineMulticlassNoWait(X, three, options(), MulticlassOptions.builder().build(), TWO)) {
            assertEquals("There is nothing to plot: this kind of model does not show its draws while it is built.",
                    assertThrows(IllegalArgumentException.class, () -> several.bartMachineWatch(null, null)).getMessage());
        }
    }
}
