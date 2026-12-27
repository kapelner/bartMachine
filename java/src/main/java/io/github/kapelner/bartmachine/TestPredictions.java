package io.github.kapelner.bartmachine;

/**
 * The predictions of new data and their errors, which {@link BartModel#bartPredictForTestData(DataTable, double[])} gives.
 *
 * @param yHat regression: the predictions; else null
 * @param yHatLabels classification: the predicted classes; else null
 * @param pHat classification: the probabilities of the positive class; else null
 * @param e regression: the response less its prediction, per row; else null
 * @param regressionErrors regression: the errors; else null
 * @param classificationErrors classification: the errors; else null
 */
public record TestPredictions(double[] yHat, String[] yHatLabels, double[] pHat, double[] e, RegressionErrors regressionErrors,
        ClassificationErrors classificationErrors) {}
