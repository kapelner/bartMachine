<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of Model::bartPredictForTestData(): the predictions of rows with a known response and R's errors of them. What does not apply is null. */
final class TestPredictions
{
    /**
     * @param ?list<float> $yHat regression: the predictions
     * @param ?list<string> $yHatLabels classification: the predicted classes (R's y_hat)
     * @param ?list<float> $pHat classification: the probabilities of the positive class
     * @param ?list<float> $e regression: the response less its prediction
     */
    public function __construct(
        public readonly ?array $yHat,
        public readonly ?array $yHatLabels,
        public readonly ?array $pHat,
        public readonly ?array $e,
        public readonly ?RegressionErrors $regressionErrors,
        public readonly ?ClassificationErrors $classificationErrors,
    ) {
    }
}
