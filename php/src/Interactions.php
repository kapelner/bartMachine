<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of Bart::interactionInvestigator(): how often two features interact, that is, how often a tree splits on one below a split on the other. */
final class Interactions
{
    /**
     * @param list<string> $featureNames the features, in the order of the model
     * @param Matrix $mean the average count over the models, for features i <= j at (i, j); NAN below the diagonal
     * @param Matrix $sd its standard deviation over the models, in the same places
     * @param int $numReplicates the number of models
     */
    public function __construct(
        public readonly array $featureNames,
        public readonly Matrix $mean,
        public readonly Matrix $sd,
        public readonly int $numReplicates,
    ) {
    }
}
