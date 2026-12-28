<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/**
 * The prior of nonparametric errors (R's error_prior), a Dirichlet-process mixture of normals: `new ErrorPrior(nu: 3, q: 0.9)`. A part that is null is not given and has the
 * value of George et al. (2019). nu and q of the Options are not used with these errors.
 */
final class ErrorPrior
{
    /**
     * @param ?float $nu the degrees of freedom of the prior of the variance of a cluster (10); above 2
     * @param ?float $q the probability that this variance is below the rough estimate of the error variance (0.95)
     * @param ?float $meanScale the scale of the means of the clusters is the largest residual of the linear regression divided by this (10)
     * @param ?int $maxClusters the prior of the concentration reaches up to the value with which about so many clusters are the most likely number (a tenth of the
     *     number of rows, rounded down, at least 2)
     * @param ?float $power the power of that prior (0.5)
     * @param ?float $concentration a fixed concentration; null: it is sampled
     */
    public function __construct(
        public readonly ?float $nu = null,
        public readonly ?float $q = null,
        public readonly ?float $meanScale = null,
        public readonly ?int $maxClusters = null,
        public readonly ?float $power = null,
        public readonly ?float $concentration = null,
    ) {
        foreach ([$nu, $q, $meanScale, $power, $concentration] as $part) {
            if ($part !== null && !is_finite($part)) {
                throw new \InvalidArgumentException('the parts of the error prior must be finite numbers');
            }
        }
    }
}
