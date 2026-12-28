<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The errors of the predictions of a quantile (Options::$quantile), as R's bart_predict_for_test_data() and k_fold_cv() give them (computed by the engine). */
final class QuantileErrors
{
    /**
     * @param float $checkLoss the mean check loss
     * @param float $pseudoR1 one minus its ratio to that of the sample quantile of the response (Koenker and Machado 1999)
     * @param float $shareBelow the share of the responses at most their predictions, about the quantile for a good model
     */
    public function __construct(public readonly float $checkLoss, public readonly float $pseudoR1, public readonly float $shareBelow)
    {
    }
}
