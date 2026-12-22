<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of Bart::varSelectionByPermute(): the features chosen by the three rules of Bleich et al. (2014). */
final class VariableSelection
{
    /**
     * @param list<string> $featureNames the features of a model of these data, in its order
     * @param list<float> $inclusion the average share of the splits on each feature
     * @param list<string> $local the features chosen by the local rule, usually the most lenient
     * @param list<string> $globalSe the features chosen by the global SE rule
     * @param list<string> $globalMax the features chosen by the global max rule, usually the strictest
     * @param list<float> $localCutoffs what the inclusion of each feature must exceed for the local rule (INF: nothing can be chosen)
     * @param list<float> $globalSeCutoffs the same for the global SE rule
     * @param float $globalMaxCutoff the same for the global max rule, one number for all features
     */
    public function __construct(
        public readonly array $featureNames,
        public readonly array $inclusion,
        public readonly array $local,
        public readonly array $globalSe,
        public readonly array $globalMax,
        public readonly array $localCutoffs,
        public readonly array $globalSeCutoffs,
        public readonly float $globalMaxCutoff,
    ) {
    }
}
