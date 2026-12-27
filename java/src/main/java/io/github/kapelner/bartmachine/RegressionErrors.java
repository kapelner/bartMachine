package io.github.kapelner.bartmachine;

/**
 * The errors of predictions of a numeric response, as R's {@code summary()} and {@code k_fold_cv()} show them (computed by the engine, the same bits
 * as R): see {@link Bart#regressionErrors}.
 *
 * @param l1 the sum of the absolute errors
 * @param l2 the sum of the squared errors
 * @param rmse the root mean squared error
 * @param pseudoRsq one minus the share of the variance of the response that the predictions leave
 */
public record RegressionErrors(double l1, double l2, double rmse, double pseudoRsq) {}
