<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The ends of an interval per row of the data. */
final class Intervals
{
    /**
     * @param list<float> $lower
     * @param list<float> $upper
     */
    public function __construct(public readonly array $lower, public readonly array $upper)
    {
    }
}
