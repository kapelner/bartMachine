<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/**
 * The size, fit and convergence of a model in one row, R's generics::glance(). null stands for what does not apply or is not known, as the fit to the
 * training data of a loaded model.
 */
final class Glance
{
    /**
     * @param string $predType regression, classification or ordinal
     * @param ?int $nobs the number of training rows
     * @param int $numPredictors the number of features
     * @param ?float $rhat split R-hat of sigma^2 or, for classification, of the number of leaves
     * @param ?float $sigma regression: the square root of the posterior mean of sigma^2; null for a heteroskedastic model
     * @param ?float $rmse regression: the in-sample root mean squared error
     * @param ?float $rSquared regression: the in-sample pseudo-R^2 (R's r.squared)
     * @param ?float $quantile the quantile that the model is of (Options::$quantile), for which the three above are null
     * @param ?float $checkLoss of such a model: the in-sample mean check loss
     * @param ?float $pseudoR1 of such a model: the in-sample pseudo R^1 (R's pseudo.r1)
     * @param ?float $noiseSdMin of a heteroskedastic model: the smallest posterior mean of s(x), the standard deviation of the noise, over the training rows
     * @param ?float $noiseSdMedian the median of them
     * @param ?float $noiseSdMax the largest of them
     * @param ?float $misclassificationError classification and ordinal: the in-sample share of errors
     */
    public function __construct(
        public readonly string $predType,
        public readonly ?int $nobs,
        public readonly int $numPredictors,
        public readonly int $numTrees,
        public readonly int $numSamples,
        public readonly int $numChains,
        public readonly ?float $rhat,
        public readonly ?float $sigma,
        public readonly ?float $rmse,
        public readonly ?float $rSquared,
        public readonly ?float $quantile,
        public readonly ?float $checkLoss,
        public readonly ?float $pseudoR1,
        public readonly ?float $noiseSdMin,
        public readonly ?float $noiseSdMedian,
        public readonly ?float $noiseSdMax,
        public readonly ?float $misclassificationError,
    ) {
    }
}
