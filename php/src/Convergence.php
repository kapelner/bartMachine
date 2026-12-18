<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** How well the Markov chains mixed, judged by the draws of sigma^2 or, for classification, of the number of leaves. */
final class Convergence
{
    /**
     * @param float $rhat split R-hat: near 1 (below 1.01, or 1.05 for a rough look) if the chains agree
     * @param float $essBulk the effective sample size for the middle of the distribution
     * @param float $essTail the effective sample size for its tails
     */
    public function __construct(public readonly float $rhat, public readonly float $essBulk, public readonly float $essTail)
    {
    }
}
