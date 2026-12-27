<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The Shapiro-Wilk test of normality, as R's shapiro.test(). */
final class ShapiroWilk
{
    /**
     * @param float $w the statistic
     * @param float $pValue small if the numbers are not from a normal distribution
     */
    public function __construct(public readonly float $w, public readonly float $pValue)
    {
    }
}
