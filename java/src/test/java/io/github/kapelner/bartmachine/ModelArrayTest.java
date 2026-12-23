package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.IOException;
import java.util.ArrayList;
import java.util.List;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

/** The reference fit and two replicates are R's bartMachineArr(fit, R = 3): their average is array_predictions.csv, to the last bit. */
class ModelArrayTest {
    @ParameterizedTest
    @CsvSource({"regression,1", "regression,4", "classification,1", "classification,4"})
    void theArrayIsRs(String name, int numThreads) throws IOException {
        Reference r = new Reference(name);
        double[] expected = r.column("array_predictions.csv", "mean");
        List<BartModel> models = new ArrayList<>(List.of(r.fit(numThreads)));
        models.addAll(Bart.replicates(r.data, r.response, r.options, 2, RunOptions.threads(numThreads)));
        assertEquals(3, models.size());
        assertArrayEquals(expected, Bart.predictBartMachineArr(models, r.data, numThreads));
        List<BartModel> array = Bart.bartMachineArr(r.data, r.response, r.options, 3, RunOptions.threads(numThreads));
        assertArrayEquals(expected, Bart.predictBartMachineArr(array, r.data, numThreads));
        assertArrayEquals(models.get(2).toBytes(), array.get(2).toBytes());
        models.forEach(BartModel::close);
        array.forEach(BartModel::close);
        assertThrows(IllegalArgumentException.class, () -> Bart.replicates(r.data, r.response, r.options, 0, RunOptions.threads(1)));
    }
}
