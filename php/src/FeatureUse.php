<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** How much the trees of a model use a feature, a row of Model::tidy(). */
final class FeatureUse
{
    /**
     * @param string $term the feature
     * @param float $inclusionProportion its share of the splits, or of the trees that split on a feature
     * @param int $count the splits, or the trees, over all draws
     */
    public function __construct(public readonly string $term, public readonly float $inclusionProportion, public readonly int $count)
    {
    }
}
