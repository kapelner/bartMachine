package io.github.kapelner.bartmachine;

/**
 * The errors of predicted probabilities of a binary response, as R's {@code summary()} and {@code k_fold_cv()} show them (computed by the engine, the
 * same bits as R): see {@link Bart#classificationErrors}.
 *
 * @param counts {@code counts[actual][predicted]}, where 0 is the class whose probability is given and 1 the other
 * @param misclassified the share of the rows predicted wrongly
 * @param brier the Brier score: the mean squared difference between the probability and the 0/1 outcome
 * @param logLoss the mean negative log likelihood of the outcomes
 */
public record ClassificationErrors(int[][] counts, double misclassified, double brier, double logLoss) {}
