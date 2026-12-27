<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** A column of the data that a model was built with, which new data need too. */
final class TrainingColumn
{
    /** @param list<string> $levels the levels of a factor; empty for a column of numbers */
    public function __construct(public readonly string $name, public readonly array $levels)
    {
    }

    public function isFactor(): bool
    {
        return $this->levels !== [];
    }
}
