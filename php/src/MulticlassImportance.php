<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of MulticlassModel::investigateVarImportance(): how much the forests of a multiclass model use each feature. */
final class MulticlassImportance
{
    /**
     * @param list<string> $featureNames the features, in the order of the model
     * @param list<string> $forests the class of every forest; of a sequential model followed by " vs later"
     * @param Matrix $byForest the share of every feature (columns) in every forest (rows)
     * @param list<float> $mean the average share of every feature over the forests, by which R sorts the features
     */
    public function __construct(
        public readonly array $featureNames,
        public readonly array $forests,
        public readonly Matrix $byForest,
        public readonly array $mean,
    ) {
    }
}
