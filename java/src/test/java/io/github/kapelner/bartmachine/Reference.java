package io.github.kapelner.bartmachine;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** One of the reference models in bindings/reference of the repository. */
final class Reference {
    static final Path DIRECTORY = Path.of("..", "bindings", "reference");

    final Path directory;
    final DataTable data;
    final Response response;
    final BartOptions options;

    Reference(String name) throws IOException {
        directory = DIRECTORY.resolve(name);
        Map<String, List<String>> columns = csv("data.csv");
        data = DataTable.builder().numbers("x1", numbers(columns.get("x1"))).numbers("x2", numbers(columns.get("x2")))
                .factor("group", columns.get("group").stream().map(v -> v.isEmpty() ? null : v).toList()).build();
        BartOptions.Builder o = BartOptions.builder();
        boolean classification = false;
        for (String line : Files.readAllLines(directory.resolve("options.txt"))) {
            String[] setting = line.split("=");
            int value = Integer.parseInt(setting[1]);
            switch (setting[0]) {
                case "num_trees" -> o.numTrees(value);
                case "num_burn_in" -> o.numBurnIn(value);
                case "num_samples" -> o.numSamples(value);
                case "num_chains" -> o.numChains(value);
                case "seed" -> o.seed(value);
                case "sparse" -> o.sparse(value != 0);
                case "sample_k" -> o.sampleK(value < 0 ? null : value != 0);
                case "use_missing_data" -> o.useMissingData(value != 0);
                case "missing_indicators" -> o.missingIndicators(value != 0);
                case "classification" -> classification = value != 0;
                default -> throw new AssertionError("unknown option " + line);
            }
        }
        options = o.build();
        response = classification ? Response.classes(columns.get("y").toArray(String[]::new)) : Response.numeric(numbers(columns.get("y")));
    }

    BartModel fit(int numThreads) {
        return Bart.bartMachine(data, response, options, RunOptions.threads(numThreads));
    }

    /** The columns of a file by name. */
    Map<String, List<String>> csv(String file) throws IOException {
        List<String> lines = Files.readAllLines(directory.resolve(file));
        String[] names = lines.get(0).split(",");
        Map<String, List<String>> out = new HashMap<>();
        for (String name : names) {
            out.put(name, new ArrayList<>());
        }
        for (String line : lines.subList(1, lines.size())) {
            String[] fields = line.split(",", -1);
            if (fields.length != names.length) {
                throw new AssertionError("a line of " + file + " has " + fields.length + " fields: " + line);
            }
            for (int j = 0; j < names.length; j++) {
                out.get(names[j]).add(fields[j]);
            }
        }
        return out;
    }

    double[] numbersOf(String name) {
        return numbers(raw(name));
    }

    List<String> factorOf(String name) {
        return raw(name).stream().map(v -> v.isEmpty() ? null : v).toList();
    }

    private List<String> raw(String name) {
        try {
            return csv("data.csv").get(name);
        } catch (IOException e) {
            throw new java.io.UncheckedIOException(e);
        }
    }

    double[] column(String file, String name) throws IOException {
        return numbers(csv(file).get(name));
    }

    static double[] numbers(List<String> values) {
        return values.stream().mapToDouble(v -> v.isEmpty() ? Double.NaN : Double.parseDouble(v)).toArray();
    }

    List<String> header(String file) throws IOException {
        return Arrays.asList(Files.readAllLines(directory.resolve(file)).get(0).split(","));
    }
}
