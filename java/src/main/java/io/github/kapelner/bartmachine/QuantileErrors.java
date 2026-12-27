package io.github.kapelner.bartmachine;

/**
 * The errors of the predictions of a quantile ({@link BartOptions#quantile()}), as R's {@code bart_predict_for_test_data()} and {@code k_fold_cv()} give them (computed by the
 * engine, the same bits as R).
 *
 * @param checkLoss the mean check loss
 * @param pseudoR1 one minus its ratio to that of the sample quantile of the response (Koenker and Machado 1999)
 * @param shareBelow the share of the responses at most their predictions, about the quantile for a good model
 */
public record QuantileErrors(double checkLoss, double pseudoR1, double shareBelow) {}
