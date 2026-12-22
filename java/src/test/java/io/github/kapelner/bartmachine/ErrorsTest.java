package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.IOException;
import org.junit.jupiter.api.Test;

/** The errors of predictions come from the engine, as R's summary() and k_fold_cv() compute them. */
class ErrorsTest {
    @Test
    void regressionErrors() {
        double[] y = {1, 2, 3, 6}, p = {1.5, 2, 2, 6};
        RegressionErrors e = Bart.regressionErrors(y, p);
        assertEquals(1.5, e.l1());
        assertEquals(1.25, e.l2());
        assertEquals(Math.sqrt(1.25 / 4), e.rmse());
        assertEquals(1 - 1.25 / 14, e.pseudoRsq());
        assertThrows(IllegalArgumentException.class, () -> Bart.regressionErrors(y, new double[3]));
    }

    @Test
    void classificationErrors() {
        double[] y = {1, 1, 0, 0, 1}, p = {0.9, 0.4, 0.2, 0.7, 0.6};
        ClassificationErrors e = Bart.classificationErrors(y, p, 0.5);
        assertArrayEquals(new int[] {2, 1}, e.counts()[0]); // actual first class: predicted first, other
        assertArrayEquals(new int[] {1, 1}, e.counts()[1]);
        assertEquals(2.0 / 5, e.misclassified());
        assertEquals((0.01 + 0.36 + 0.04 + 0.49 + 0.16) / 5, e.brier(), 1e-15);
        assertArrayEquals(new int[] {1, 2}, Bart.classificationErrors(y, p, 0.65).counts()[0]);
    }

    @Test
    void crossValidationErrorsAreTheEngines() throws IOException {
        Reference r = new Reference("regression");
        BartOptions options = BartOptions.builder().numTrees(10).numBurnIn(50).numSamples(100).numChains(1).seed(1).build();
        CrossValidation cv = Bart.crossValidate(r.data, r.response, options, Grid.builder().numTrees(10, 20).build(), 3, RunOptions.threads(1));
        for (int g = 0; g < 2; g++) {
            assertEquals(Bart.regressionErrors(r.response.values(), cv.predictions().column(g)).rmse(), cv.errors()[g]);
        }
        Reference c = new Reference("classification");
        CrossValidation ccv = Bart.crossValidate(c.data, c.response, c.options.toBuilder().numChains(1).build(), Grid.builder().numTrees(10).build(), 3,
                RunOptions.threads(1));
        assertEquals(Bart.classificationErrors(c.response.values(), ccv.predictions().column(0), 0.5).brier(), ccv.oosError()[0]);
        assertEquals(Bart.classificationErrors(c.response.values(), ccv.predictions().column(0), 0.5).logLoss(), ccv.logLoss()[0]);
    }
}
