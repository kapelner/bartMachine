package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.IOException;
import java.nio.file.Files;
import java.util.Arrays;
import java.util.Map;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/** R's bart_machine_convergence_diagnostics() and its print() of the reference models (make_convergence_reference.R), number for number. */
class ConvergenceTest {
    private static void same(Reference r, String name, ConvergenceDiagnostics d) throws IOException {
        sameValues(name, NodesTest.numbersOf(r.directory.resolve("convergence_" + name + "_values.txt")), d);
        assertEquals(Files.readString(r.directory.resolve("convergence_" + name + ".txt")), d.text(), name);
        assertEquals(d.text(), d.toString());
    }

    static void sameValues(String name, Map<String, double[]> values, ConvergenceDiagnostics d) {
        assertEquals(values.keySet(), new java.util.HashSet<>(d.values().names()), name);
        for (Map.Entry<String, double[]> e : values.entrySet()) {
            double[] expected = e.getValue().clone();
            if (java.util.Set.of("row", "rows", "chains_f").contains(e.getKey())) {
                for (int i = 0; i < expected.length; i++) {
                    expected[i] -= 1; // R's reference numbers these from 1, this package from 0 (NaN stays NaN)
                }
            }
            assertArrayEquals(expected, d.values().get(e.getKey()), name + ": " + e.getKey());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theDiagnosticsAreRs(String kind) throws IOException {
        Reference r = new Reference(kind);
        try (BartModel model = r.fit(1)) {
            same(r, "fit", model.bartMachineConvergenceDiagnostics(r.data, ConvergenceOptions.defaults(), 2));
            if (kind.equals("regression")) {
                same(r, "rows", model.bartMachineConvergenceDiagnostics(r.data, new ConvergenceOptions(0, null, 1.05, 0.2, 0.4, 1, 1).withRows(4, 0, 59, 21, 36), 1));
                BartOptions uneven = r.options.toBuilder().numChains(3).thin(2).dispersedStarts(true).build();
                try (BartModel three = Bart.bartMachine(r.data, r.response, uneven, RunOptions.threads(2))) {
                    same(r, "uneven", three.bartMachineConvergenceDiagnostics(r.data, new ConvergenceOptions(7, null, 1.01, 0.1, 0.5, 1.96, 10), 1));
                }
            }
            ConvergenceDiagnostics first = model.bartMachineConvergenceDiagnostics(r.data, ConvergenceOptions.defaults().withRows(0, 59), 1);
            double[] quantity = first.values().get("quantity"), row = first.values().get("row");
            int firstF = 0;
            while (quantity[firstF] != 3) {
                firstF++;
            }
            assertEquals(0, row[firstF]); // rows count from 0: the first training row is row 0
            assertEquals(59, row[firstF + 1]);
            assertArrayEquals(new double[] {0, 59}, first.values().get("rows"));
            assertEquals(0, Arrays.stream(first.values().get("chains_f")).min().getAsDouble());
            assertThrows(IllegalArgumentException.class, () -> model.bartMachineConvergenceDiagnostics(r.data, ConvergenceOptions.defaults().withRows(60), 1));
            assertThrows(IllegalArgumentException.class, () -> model.bartMachineConvergenceDiagnostics(r.data, ConvergenceOptions.defaults().withRows(-1), 1));
            assertThrows(IllegalArgumentException.class, () -> model.bartMachineConvergenceDiagnostics(null, ConvergenceOptions.defaults(), 1));
        }
        try (BartModel loaded = (BartModel) Bart.bartMachineLoad(r.directory.resolve("model.bart"))) {
            same(r, "loaded", loaded.bartMachineConvergenceDiagnostics());
        }
    }
}
