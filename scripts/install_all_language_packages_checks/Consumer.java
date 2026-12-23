import io.github.kapelner.bartmachine.*;
import java.nio.file.*;
import java.util.*;

public class Consumer {
    public static void main(String[] args) throws Exception {
        Path ref = Path.of(args[0]);
        List<String> lines = Files.readAllLines(ref.resolve("data.csv"));
        int n = lines.size() - 1;
        double[] x1 = new double[n], x2 = new double[n];
        List<String> group = new ArrayList<>();
        for (int i = 0; i < n; i++) {
            String[] f = lines.get(i + 1).split(",", -1);
            x1[i] = f[0].isEmpty() ? Double.NaN : Double.parseDouble(f[0]);
            x2[i] = f[1].isEmpty() ? Double.NaN : Double.parseDouble(f[1]);
            group.add(f[2].isEmpty() ? null : f[2]);
        }
        DataTable x = DataTable.builder().numbers("x1", x1).numbers("x2", x2).factor("group", group).build();
        List<String> p = Files.readAllLines(ref.resolve("predictions.csv"));
        double[] expected = p.subList(1, p.size()).stream().mapToDouble(l -> Double.parseDouble(l.split(",")[0])).toArray();
        try (BartModel model = (BartModel) Bart.bartMachineLoad(ref.resolve("model.bart"))) {
            double[] predicted = model.predict(x);
            System.out.println("engine " + Bart.engineVersion() + ", " + n + " rows, equal to predictions.csv: " + Arrays.equals(predicted, expected));
            if (!Arrays.equals(predicted, expected)) System.exit(1);
        }
    }
}
