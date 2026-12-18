<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of Bart::crossValidate(). */
final class CrossValidation
{
    /**
     * @param Matrix $predictions the out-of-fold prediction for every row of the data (rows) at every point of the grid (columns)
     * @param list<float> $errors the error of these predictions at every point: the root mean squared error or, for classification, the share of
     *     rows on the wrong side of the probability 1/2
     * @param int $best the point with the smallest error, from 0
     * @param list<Options> $points the options at every point
     */
    public function __construct(
        public readonly Matrix $predictions,
        public readonly array $errors,
        public readonly int $best,
        public readonly array $points,
    ) {
    }
}
