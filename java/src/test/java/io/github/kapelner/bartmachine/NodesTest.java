package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.junit.jupiter.api.Test;

/**
 * The node functions, the model matrix, the linearity test and the early stop of permutation tests against bindings/reference/nodes
 * (make_nodes_reference.R): every number equal, as cpp_tests/test_c_nodes.c checks in C.
 */
class NodesTest {
    private static final int K = 9;

    /** The lines "name numbers..." of a reference file. */
    static Map<String, double[]> numbersOf(Path file) throws IOException {
        Map<String, double[]> out = new HashMap<>();
        for (String line : Files.readAllLines(file)) {
            String[] fields = line.split(" ");
            out.put(fields[0], Arrays.stream(fields, 1, fields.length).mapToDouble(v -> v.equals("nan") ? Double.NaN : Double.parseDouble(v)).toArray());
        }
        return out;
    }

    private static void same(Map<String, double[]> reference, String name, double[] values) {
        assertTrue(reference.containsKey(name), name);
        assertArrayEquals(reference.get(name), values, name);
    }

    private static DataTable firstRows(Reference r, int n) {
        return DataTable.builder().numbers("x1", Arrays.copyOf(r.numbersOf("x1"), n)).numbers("x2", Arrays.copyOf(r.numbersOf("x2"), n))
                .factor("group", r.factorOf("group").subList(0, n)).build();
    }

    @ParameterizedTest
    @ValueSource(strings = {"regression", "classification"})
    void theNodesAreRs(String name) throws IOException {
        Reference r = new Reference(name);
        Map<String, double[]> reference = numbersOf(Reference.DIRECTORY.resolve("nodes").resolve(name + ".txt"));
        double[] y = r.response.values();
        same(reference, "ols_residuals", Bart.olsResiduals(r.data, y));
        same(reference, "model_matrix", Bart.dummifyData(r.data, null).toArray());
        BartOptions options = r.options.toBuilder().keepLeafYAvg(true).build();
        assertTrue(options.keepLeafYAvg());
        int n = r.data.rows();
        try (BartModel model = Bart.bartMachine(r.data, r.response, options, RunOptions.threads(1))) {
            int g = model.numDraws(), m = model.numTrees();
            DataTable first = firstRows(r, K);
            Matrix weights = model.getProjectionWeights(r.data, first, 1);
            same(reference, "projection_weights", weights.toArray());
            Matrix all = model.getProjectionWeights(r.data, null, 3);
            for (int i = 0; i < n; i++) {
                for (int s = 0; s < K; s++) {
                    assertEquals(weights.get(s, i), all.get(s, i));
                }
            }
            byte[] same = model.nodePredictionTrainingDataIndices(r.data, first);
            double[] counts = new double[K * g * m];
            double[] firstTwo = new double[K * 2 * m * n];
            for (int i = 0; i < n; i++) {
                for (int t = 0; t < m; t++) {
                    for (int d = 0; d < g; d++) {
                        for (int s = 0; s < K; s++) {
                            int v = same[s + K * (d + g * (t + m * i))];
                            counts[s + K * (d + g * t)] += v;
                            if (d < 2) {
                                firstTwo[s + K * (d + 2 * (t + m * i))] = v;
                            }
                        }
                    }
                }
            }
            same(reference, "same_leaf_counts", counts);
            same(reference, "same_leaf_samples_1_2", firstTwo);
            int[] leaf = model.leaves(r.data), leafStar = model.leaves(first);
            for (int i = 0; i < n; i++) {
                for (int t = 0; t < m; t++) {
                    for (int d = 0; d < g; d++) {
                        for (int s = 0; s < K; s++) {
                            assertEquals(same[s + K * (d + g * (t + m * i))] == 1, leafStar[s + K * (d + g * t)] == leaf[i + n * (d + g * t)]);
                        }
                    }
                }
            }
            for (int sample : new int[] {0, 39}) {
                Results nodes = model.extractRawNodeData(r.data, sample);
                assertEquals(13, nodes.names().size());
                for (String column : nodes.names()) {
                    same(reference, "nodes_" + (sample + 1) + "." + column, nodes.get(column));
                }
                Results without = model.extractRawNodeData(null, sample);
                assertTrue(Arrays.stream(without.get("num_records")).allMatch(Double::isNaN));
                assertArrayEquals(nodes.get("leaf_value"), without.get("leaf_value"));
            }
            assertThrows(IllegalArgumentException.class, () -> model.extractRawNodeData(first, 0));
            assertThrows(IllegalArgumentException.class, () -> model.extractRawNodeData(r.data, g));
            try (BartModel loaded = BartModel.fromBytes(model.toBytes())) {
                Results nodes = loaded.extractRawNodeData(r.data, 39);
                same(reference, "nodes_40.num_records", nodes.get("num_records"));
                assertTrue(Arrays.stream(nodes.get("y_avg")).allMatch(Double::isNaN));
                same(reference, "projection_weights", loaded.getProjectionWeights(r.data, first, 2).toArray());
            }
            if (reference.containsKey("permutation.fit")) {
                int stopAfter = Bart.permutationStopAfter(0.2, 19);
                same(reference, "permutation.stop_after", new double[] {stopAfter});
                for (int threads : new int[] {1, 3}) {
                    PermutationTest test = Bart.covImportanceTest(r.data, r.response, options, List.of("x2"), 19, 0.2, RunOptions.threads(threads));
                    same(reference, "permutation.fit", new double[] {test.fit()});
                    same(reference, "permutation.permuted_fits", test.permutedFits());
                    same(reference, "permutation.p_value", new double[] {test.pValue()});
                }
                assertEquals(0, Bart.permutationStopAfter(Double.NaN, 19));
                assertEquals(5, Bart.permutationStopAfter(0.05, 99));
                assertThrows(IllegalArgumentException.class, () -> Bart.permutationStopAfter(1.5, 19));
            }
        }
    }

    @Test
    void theLinearityTestIsRs() throws IOException {
        Path directory = Reference.DIRECTORY.resolve("wrappers");
        List<String> lines = Files.readAllLines(directory.resolve("data.csv"));
        List<String> header = Arrays.asList(lines.get(0).split(","));
        List<String[]> rows = lines.subList(1, lines.size()).stream().map(l -> l.split(",")).toList();
        double[] x1 = rows.stream().mapToDouble(f -> Double.parseDouble(f[header.indexOf("x1")])).toArray();
        double[] x2 = rows.stream().mapToDouble(f -> Double.parseDouble(f[header.indexOf("x2")])).toArray();
        double[] endTime = rows.stream().mapToDouble(f -> Double.parseDouble(f[header.indexOf("end_time")])).toArray();
        List<String> g = rows.stream().map(f -> f[header.indexOf("g")]).toList();
        DataTable data = DataTable.builder().numbers("x1", x1).numbers("x2", x2).factor("g", g).build();
        Map<String, double[]> reference = numbersOf(Reference.DIRECTORY.resolve("nodes").resolve("linearity.txt"));
        same(reference, "ols_residuals", Bart.olsResiduals(data, endTime));
        BartOptions options = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(2).seed(11).build();
        for (int threads : new int[] {1, 4}) {
            PermutationTest test = Bart.linearityTest(data, endTime, options, 19, 0.2, RunOptions.threads(threads));
            assertTrue(test.permutedFits().length < 19);
            same(reference, "permutation.fit", new double[] {test.fit()});
            same(reference, "permutation.permuted_fits", test.permutedFits());
            same(reference, "permutation.p_value", new double[] {test.pValue()});
        }
    }
}
