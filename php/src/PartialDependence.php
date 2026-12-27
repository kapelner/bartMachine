<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of Model::pdPlot(): the average predictions when a feature has each of some values, and R's plot of them. */
final class PartialDependence
{
    /**
     * @param list<float> $values the values of the feature
     * @param Matrix $averages a row per value and a column per posterior draw; rowMeans() is the usual curve. For classification on the probit scale
     * @param ?Figure $figure the curve with its credible band; null with plot: false
     */
    public function __construct(public readonly array $values, public readonly Matrix $averages, public readonly ?Figure $figure)
    {
    }
}
