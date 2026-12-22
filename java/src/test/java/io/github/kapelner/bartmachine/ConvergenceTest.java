package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.IOException;
import java.nio.file.Files;
import java.util.Map;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/** R's bart_machine_convergence_diagnostics() and its print() of the reference models (make_convergence_reference.R), number for number. */
class ConvergenceTest {
    private static void same(Reference r, String name, ConvergenceDiagnostics d) throws IOException {
        Map<String, double[]> values = NodesTest.numbersOf(r.directory.resolve("convergence_" + name + "_values.txt"));
        assertEquals(values.keySet(), new java.util.HashSet<>(d.values().names()), name);
        for (Map.Entry<String, double[]> e : values.entrySet()) {
            assertArrayEquals(e.getValue(), d.values().get(e.getKey()), name + ": " + e.getKey());
        }
        assertEquals(Files.readString(r.directory.resolve("convergence_" + name + ".txt")), d.text(), name);
        assertEquals(d.text(), d.toString());
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theDiagnosticsAreRs(String kind) throws IOException {
        Reference r = new Reference(kind);
        try (BartModel model = r.fit(1)) {
            same(r, "fit", model.convergenceDiagnostics(r.data, ConvergenceOptions.defaults(), 2));
            if (kind.equals("regression")) {
                same(r, "rows", model.convergenceDiagnostics(r.data, new ConvergenceOptions(0, null, 1.05, 0.2, 0.4, 1, 1).withRows(5, 1, 60, 22, 37), 1));
                BartOptions uneven = r.options.toBuilder().numChains(3).thin(2).dispersedStarts(true).build();
                try (BartModel three = BartModel.fit(r.data, r.response, uneven, RunOptions.threads(2))) {
                    same(r, "uneven", three.convergenceDiagnostics(r.data, new ConvergenceOptions(7, null, 1.01, 0.1, 0.5, 1.96, 10), 1));
                }
            }
            assertThrows(IllegalArgumentException.class, () -> model.convergenceDiagnostics(r.data, ConvergenceOptions.defaults().withRows(61), 1));
            assertThrows(IllegalArgumentException.class, () -> model.convergenceDiagnostics(null, ConvergenceOptions.defaults(), 1));
        }
        try (BartModel loaded = BartModel.load(r.directory.resolve("model.bart"))) {
            same(r, "loaded", loaded.convergenceDiagnostics());
        }
    }
}
