package io.github.kapelner.bartmachine;

/**
 * The predictions of a quantile for data whose response is known, and their errors: the result of {@link ExtendedModel#bartPredictForTestData(DataTable, double[])}.
 *
 * @param yHat the predicted quantiles
 * @param e the response minus them
 * @param errors the errors
 */
public record QuantileTestPredictions(double[] yHat, double[] e, QuantileErrors errors) {}
