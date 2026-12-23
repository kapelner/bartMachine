<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The four figures of Plots::plotConvergenceDiagnostics(), with R's names of them; null: not asked for. */
final class ConvergencePlots
{
    /**
     * @param ?Figure $sigsqs sigma^2 by iteration of every chain, with the burn-in marked; null also for a classification
     * @param ?Figure $mhAcceptance the share of the trees whose proposal was accepted, by iteration and chain
     * @param ?Figure $numNodes the numbers of nodes of the trees by posterior draw
     * @param ?Figure $treeDepths the depths of the trees by posterior draw
     */
    public function __construct(
        public readonly ?Figure $sigsqs,
        public readonly ?Figure $mhAcceptance,
        public readonly ?Figure $numNodes,
        public readonly ?Figure $treeDepths,
    ) {
    }
}
