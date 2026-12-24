<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** What ExtendedModel::pdPlot() gives of an ordinal model */
final class OrdinalPartialDependence
{
    /**
     * @param list<float> $values those that the feature was set to
     * @param array<string, Matrix> $averages by the label of a level, from the lowest, its average probability over the rows of the data: a row per value and a column
     *     per draw
     * @param Matrix $latent the average latent mean, whose larger values mean higher levels: a row per value and a column per draw
     * @param ?Figure $figure R's plot of the probabilities, a panel per level, if it was asked for
     */
    public function __construct(public readonly array $values, public readonly array $averages, public readonly Matrix $latent, public readonly ?Figure $figure)
    {
    }
}
