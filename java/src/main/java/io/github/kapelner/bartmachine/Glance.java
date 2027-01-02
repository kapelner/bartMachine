package io.github.kapelner.bartmachine;

/**
 * The size, fit and convergence of a model in one row, R's {@code generics::glance()}. NaN stands for what does not apply or is not known, as the
 * fit to the training data of a loaded model.
 *
 * @param predType {@code regression}, {@code classification} or {@code ordinal}
 * @param nobs the number of training rows; NaN for a loaded model
 * @param numPredictors the number of features
 * @param numTrees the number of trees
 * @param numSamples the number of posterior draws
 * @param numChains the number of chains
 * @param rhat split R-hat of sigma^2 or, for classification, of the number of leaves
 * @param sigma regression: the square root of the posterior mean of sigma^2; NaN for a heteroskedastic model
 * @param rmse regression: the in-sample root mean squared error
 * @param rSquared regression: the in-sample pseudo-R^2 (R's {@code r.squared})
 * @param quantile the quantile of the response that the model is of ({@link BartOptions#quantile()}), for which the three above are NaN
 * @param checkLoss of such a model: the in-sample mean check loss
 * @param pseudoR1 of such a model: the in-sample pseudo R^1 (R's {@code pseudo.r1})
 * @param noiseSdMin of a heteroskedastic model: the smallest posterior mean of s(x), the standard deviation of the noise, over the training rows
 * @param noiseSdMedian the median of them
 * @param noiseSdMax the largest of them
 * @param misclassificationError classification and ordinal: the in-sample share of errors
 */
public record Glance(String predType, double nobs, int numPredictors, int numTrees, int numSamples, int numChains, double rhat, double sigma, double rmse,
        double rSquared, double quantile, double checkLoss, double pseudoR1, double noiseSdMin, double noiseSdMedian, double noiseSdMax,
        double misclassificationError) {}
