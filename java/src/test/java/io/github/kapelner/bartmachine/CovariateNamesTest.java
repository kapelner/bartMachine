package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.stream.IntStream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

/** Covariates with the name of a column that the model adds, and the imputation of the covariates of causal forests. */
class CovariateNamesTest {
    private static final int n = 60;
    private static final RunOptions ONE = RunOptions.threads(1);
    private static final BartOptions OPTIONS = BartOptions.builder().numTrees(5).numBurnIn(10).numSamples(20).numChains(1).seed(3).build();
    private static final BartOptions FOREST = BcfModel.defaultOptions().toBuilder().numTrees(5).numBurnIn(10).numSamples(20).numChains(1).seed(3).build();
    private static final double[] x1 = each(i -> i * 37 % n / 60.0), x2 = each(i -> i * 23 % n / 60.0), z = each(i -> i % 2), time = each(i -> 1 + i % 4);
    private static final double[] y = each(i -> x1[i] + z[i] + 0.1 * (i % 3));

    private static double[] each(java.util.function.IntToDoubleFunction f) {
        return IntStream.range(0, n).mapToDouble(f).toArray();
    }

    private static DataTable named(String name, int rows) {
        return DataTable.builder().numbers(name, java.util.Arrays.copyOf(x1, rows)).numbers("x2", java.util.Arrays.copyOf(x2, rows)).build();
    }

    private static double[][] histories(int rows) {
        return IntStream.range(0, rows).mapToObj(i -> time[i] > 2 ? new double[] {1} : new double[0]).toArray(double[][]::new);
    }

    private static BartMachineBuild<? extends SavedModel> start(String kind, DataTable x, BartOptions o) {
        WrapperOptions w = WrapperOptions.defaults();
        return switch (kind) {
            case "survival" -> Bart.bartMachineSurvivalNoWait(x, time, IntStream.range(0, n).map(i -> i % 2).toArray(), o, w, ONE);
            case "competing_risks" -> Bart.bartMachineCompetingRisksNoWait(x, time, IntStream.range(0, n).map(i -> i % 3).toArray(), o, w, ONE);
            case "recurrent" -> Bart.bartMachineRecurrentNoWait(x, histories(n), time, o, w, ONE);
            case "causal" -> Bart.bartMachineCausalNoWait(x, z, y, o, w, ONE);
            default -> Bart.bartMachineBcfNoWait(x, z, y, FOREST, BcfOptions.defaults(), ONE);
        };
    }

    private static SavedModel fit(String kind, DataTable x, BartOptions o) {
        WrapperOptions w = WrapperOptions.defaults();
        return switch (kind) {
            case "survival" -> Bart.bartMachineSurvival(x, time, IntStream.range(0, n).map(i -> i % 2).toArray(), o, w, ONE);
            case "competing_risks" -> Bart.bartMachineCompetingRisks(x, time, IntStream.range(0, n).map(i -> i % 3).toArray(), o, w, ONE);
            case "recurrent" -> Bart.bartMachineRecurrent(x, histories(n), time, o, w, ONE);
            case "causal" -> Bart.bartMachineCausal(x, z, y, o, w, ONE);
            default -> Bart.bartMachineBcf(x, z, y, FOREST, BcfOptions.defaults(), ONE);
        };
    }

    private static double[] predicted(SavedModel model, DataTable x) {
        int rows = x.rows();
        return switch (model) {
            case BcfModel m -> m.bcfEffects(x, null, 0.95, ONE).get("cate_mean");
            case WrapperModel m -> switch (m.kind()) {
                case CAUSAL -> m.predictCausal(x, null, 0.95, ONE).get("cate_mean");
                case RECURRENT -> m.predictRecurrent(x, histories(rows), java.util.Arrays.copyOf(time, rows), 0.95, ONE).get("expected_mean");
                default -> m.predictSurvival(x, Double.NaN, 0.95, ONE).get("survival_mean");
            };
            default -> throw new AssertionError(model);
        };
    }

    @ParameterizedTest
    @CsvSource({"survival, time", "competing_risks, time", "recurrent, num_previous", "causal, treatment", "causal, propensity_score", "bcf, propensity"})
    void aCovariateNamedAsAnAddedColumnIsRenamedInTheTrees(String kind, String name) {
        SavedModel[] models = new SavedModel[3];
        String[] fitting = StudiesTest.printed(() -> models[0] = fit(kind, named(name, n), OPTIONS));
        String[] waiting = StudiesTest.printed(() -> models[1] = start(kind, named(name, n), OPTIONS).bartMachineWait());
        for (String[] printed : List.of(fitting, waiting)) {
            assertEquals("", printed[0]);
            assertTrue(printed[1].startsWith("Warning: ") && printed[1].contains("\"" + name + "\" is called \"x_" + name + "\""), printed[1]);
        }
        byte[] file = models[0].toBytes();
        assertArrayEquals(file, models[1].toBytes());
        assertArrayEquals(new String[] {"", ""}, StudiesTest.printed(() -> models[2] = Bart.fromBytes(file)));
        try (SavedModel plain = fit(kind, named("x1", n), OPTIONS)) { // the name changes nothing but the name
            for (SavedModel model : models) {
                assertArrayEquals(predicted(plain, named("x1", 5)), predicted(model, named(name, 5)));
                model.close();
            }
        }
    }

    @Test
    void inInteractionConstraintsTheNameIsTheCovariate() {
        BartOptions.Builder o = OPTIONS.toBuilder();
        try (SavedModel named = fit("survival", named("time", n), o.interactionConstraints(List.of(List.of("time", "x2"), List.of("2"))).build());
                SavedModel plain = fit("survival", named("x1", n), o.interactionConstraints(List.of(List.of("x1", "x2"), List.of("time"))).build())) {
            assertArrayEquals(predicted(plain, named("x1", 5)), predicted(named, named("time", 5)));
        }
        assertThrows(IllegalArgumentException.class, () -> fit("survival", named("x1", n), o.interactionConstraints(List.of(List.of("3"))).build()));
    }

    /** x3 misses every 7th value and g every 9th. */
    private static DataTable missing(int rows) {
        return DataTable.builder().numbers("x1", java.util.Arrays.copyOf(x1, rows)).numbers("x3", IntStream.range(0, rows).mapToDouble(i -> i % 7 == 0 ? Double.NaN : x1[i]).toArray())
                .factor("g", IntStream.range(0, rows).mapToObj(i -> i % 9 == 0 ? null : x1[i] > 0.66 ? "c" : x1[i] > 0.33 ? "b" : "a").toList(), List.of("a", "b", "c")).build();
    }

    private static void assertMessage(String part, Runnable action) {
        String message = assertThrows(IllegalArgumentException.class, action::run).getMessage();
        assertTrue(message.contains(part), message);
    }

    @Test
    void causalForestsImputeTheirCovariates() {
        DataTable complete = DataTable.builder().numbers("x1", new double[] {0.2}).numbers("x3", new double[] {0.2}).factor("g", List.of("a")).build();
        try (BcfModel m = Bart.bartMachineBcf(missing(n), z, y, FOREST, BcfOptions.defaults(), ONE); BcfModel loaded = BcfModel.fromBytes(m.toBytes())) {
            assertTrue(m.summary().contains("missing values imputed: 9 of x3, 7 of g\n"), m.summary());
            assertArrayEquals(m.bcfEffects(complete, null, 0.95, ONE).get("cate_mean"), loaded.bcfEffects(complete, null, 0.95, ONE).get("cate_mean"));
            assertMessage("no models to impute", () -> loaded.bcfEffects(missing(3), null, 0.95, ONE));
            m.checkCausalAssumptions(missing(n), CheckOptions.builder().plot(false).build(), ONE).close();
        }
        double[] scores = each(i -> 0.5); // given, as scores that are estimated anew can differ in the last bit and then fall on the other side of a split
        try (BcfModel m = Bart.bartMachineBcf(missing(n), z, y, FOREST, BcfOptions.builder().propensityScores(scores).build(), ONE)) {
            assertArrayEquals(m.fitResults().get("cate_mean"), m.bcfEffects(missing(n), scores, 0.95, ONE).get("cate_mean"), 1e-12);
        }
        assertMessage("missing values", () -> Bart.bartMachineBcf(missing(n), z, y, FOREST, BcfOptions.builder().impute(false).build(), ONE));
    }
}
