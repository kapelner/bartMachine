<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/**
 * The errors of predicted probabilities of a binary response, as R's summary() and k_fold_cv() show them (computed by the engine): see
 * Bart::classificationErrors().
 */
final class ClassificationErrors
{
    /**
     * @param array{array{int, int}, array{int, int}} $counts [actual][predicted], where 0 is the class whose probability is given and 1 the other
     * @param float $misclassified the share of the rows predicted wrongly
     * @param float $brier the Brier score: the mean squared difference between the probability and the 0/1 outcome
     * @param float $logLoss the mean negative log likelihood of the outcomes
     */
    public function __construct(
        public readonly array $counts,
        public readonly float $misclassified,
        public readonly float $brier,
        public readonly float $logLoss,
    ) {
    }
}
