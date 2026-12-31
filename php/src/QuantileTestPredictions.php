<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of ExtendedModel::bartPredictForTestData(): the predictions of a quantile for rows with a known response, and R's errors of them. */
final class QuantileTestPredictions
{
    /**
     * @param list<float> $yHat the predicted quantiles
     * @param list<float> $e the response less its prediction
     */
    public function __construct(public readonly array $yHat, public readonly array $e, public readonly QuantileErrors $errors)
    {
    }
}
