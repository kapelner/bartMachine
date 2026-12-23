<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of MulticlassModel::pdPlot(): the average probabilities of the classes when a feature has each of some values, and R's plot of them. */
final class MulticlassPartialDependence
{
    /**
     * @param list<float> $values the values of the feature
     * @param array<string, Matrix> $averages by class, a matrix with a row per value and a column per posterior draw
     * @param ?Figure $figure a panel per class with one scale; null with plot: false
     */
    public function __construct(public readonly array $values, public readonly array $averages, public readonly ?Figure $figure)
    {
    }
}
