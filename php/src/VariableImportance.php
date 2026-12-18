<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The result of Bart::variableImportance(): how much models of the same data use each feature. */
final class VariableImportance
{
    /**
     * @param list<string> $featureNames the features, in the order of the model
     * @param Matrix $inclusion the share of every feature (columns) in every model (rows)
     */
    public function __construct(public readonly array $featureNames, public readonly Matrix $inclusion)
    {
    }

    /** @return list<float> the average share of every feature over the models */
    public function mean(): array
    {
        $out = [];
        for ($j = 0; $j < $this->inclusion->columns; $j++) {
            $out[] = array_sum($this->inclusion->column($j)) / $this->inclusion->rows;
        }
        return $out;
    }

    /** @return list<float> the standard deviation of the share of every feature over the models; NAN with one model */
    public function sd(): array
    {
        $n = $this->inclusion->rows;
        $out = [];
        foreach ($this->mean() as $j => $mean) {
            $sum = 0.0;
            foreach ($this->inclusion->column($j) as $v) {
                $sum += ($v - $mean) ** 2;
            }
            $out[] = $n < 2 ? NAN : sqrt($sum / ($n - 1));
        }
        return $out;
    }
}
