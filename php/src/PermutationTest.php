<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of Bart::covImportanceTest(). */
final class PermutationTest
{
    /**
     * @param float $fit how well the model fits its training data: the pseudo R^2 or, for classification, the share of records misclassified, or with
     *     three or more classes the multiclass Brier score, or for an ordinal response the ranked probability score
     * @param list<float> $permutedFits the same of models of permuted data
     * @param float $pValue (b + 1) / (number of permutations + 1), where b of the permuted fits are at least as good as $fit
     */
    public function __construct(public readonly float $fit, public readonly array $permutedFits, public readonly float $pValue)
    {
    }
}
