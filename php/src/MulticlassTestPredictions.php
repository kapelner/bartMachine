<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of MulticlassModel::bartPredictForTestData(): the predictions of rows of known classes and the errors of them. */
final class MulticlassTestPredictions
{
    /**
     * @param list<string> $yHat the most probable class of every row
     * @param Matrix $pHat the probabilities: a row per row and a column per class ($classLabels of the model)
     * @param Results $errors those of MulticlassModel::errors(): counts, misclassified, brier, log_loss
     */
    public function __construct(public readonly array $yHat, public readonly Matrix $pHat, public readonly Results $errors)
    {
    }
}
