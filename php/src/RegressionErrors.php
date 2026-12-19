<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The errors of predictions of a numeric response, as R's summary() and k_fold_cv() show them (computed by the engine): see Bart::regressionErrors(). */
final class RegressionErrors
{
    /**
     * @param float $l1 the sum of the absolute errors
     * @param float $l2 the sum of the squared errors
     * @param float $rmse the root mean squared error
     * @param float $pseudoRsq one minus the share of the variance of the response that the predictions leave
     */
    public function __construct(public readonly float $l1, public readonly float $l2, public readonly float $rmse, public readonly float $pseudoRsq)
    {
    }
}
