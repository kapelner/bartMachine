package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.IOException;
import java.util.Arrays;
import java.util.List;
import org.junit.jupiter.api.Test;

/** The average of the predictions of several models, by the engine as R's predict() of a bartMachineArr. */
class AveragePredictionTest {
    @Test
    void averages() throws IOException {
        Reference r = new Reference("regression");
        BartOptions options = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(1).seed(1).build();
        try (BartModel m = Bart.bartMachine(r.data, r.response, options, RunOptions.threads(1));
                BartModel other = Bart.bartMachine(r.data, r.response, options.toBuilder().seed(2).build(), RunOptions.threads(1));
                BartModel classifier = new Reference("classification").fit(1)) {
            assertArrayEquals(m.predict(r.data, 1), Bart.predictBartMachineArr(List.of(m, m), r.data, 1));
            double[] average = Bart.predictBartMachineArr(List.of(m, other), r.data, 4);
            assertArrayEquals(average, Bart.predictBartMachineArr(List.of(m, other), r.data, 1));
            assertFalse(Arrays.equals(average, m.predict(r.data, 1)));
            assertThrows(IllegalArgumentException.class, () -> Bart.predictBartMachineArr(List.of(m, classifier), r.data, 1));
            assertThrows(IllegalArgumentException.class, () -> Bart.predictBartMachineArr(List.of(), r.data, 1));
        }
    }
}
