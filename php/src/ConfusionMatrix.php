<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** R's confusion_matrix of out-of-fold predictions of two classes. */
final class ConfusionMatrix
{
    /**
     * @param array{string, string} $classes the class whose probability is predicted, then the other: the names of the first two rows (the actual
     *     classes) and of the first two columns (the predicted ones)
     * @param Matrix $values 3 x 3: the counts and, in the last column and the last row, the shares of errors, rounded to 3 decimals as in R
     */
    public function __construct(public readonly array $classes, public readonly Matrix $values)
    {
    }
}
