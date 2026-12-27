<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/**
 * A matrix of numbers. It keeps them as bytes, 8 per number, which takes half the memory of a PHP array.
 */
final class Matrix
{
    /**
     * @param string $bytes the numbers column by column, as the machine has them
     * @internal
     */
    public function __construct(public readonly int $rows, public readonly int $columns, private readonly string $bytes)
    {
    }

    public function get(int $row, int $column): float
    {
        $this->check($row, $this->rows, 'row');
        $this->check($column, $this->columns, 'column');
        return unpack('d', $this->bytes, 8 * ($row + $this->rows * $column))[1];
    }

    /** @return list<float> */
    public function row(int $row): array
    {
        $this->check($row, $this->rows, 'row');
        $out = [];
        for ($j = 0; $j < $this->columns; $j++) {
            $out[] = unpack('d', $this->bytes, 8 * ($row + $this->rows * $j))[1];
        }
        return $out;
    }

    /** @return list<float> */
    public function column(int $column): array
    {
        $this->check($column, $this->columns, 'column');
        return Native::unpackDoubles(substr($this->bytes, 8 * $this->rows * $column, 8 * $this->rows));
    }

    /**
     * The average of every row: of posterior draws, the posterior means. As R's summaries compute it (the engine's reduction: the same bits as R).
     *
     * @return list<float>
     */
    public function rowMeans(): array
    {
        return Native::reduce($this->bytes, $this->rows, $this->columns, true, true, false);
    }

    /**
     * The average of every column, as R's summaries compute it. With $skipNan, as R's colMeans(x, na.rm = TRUE) in bartMachine's summaries, such as
     * of the errors of Bart::rmseByNumTrees(); a column of NaN only then gives NaN.
     *
     * @return list<float>
     */
    public function columnMeans(bool $skipNan = false): array
    {
        return Native::reduce($this->bytes, $this->rows, $this->columns, false, true, $skipNan);
    }

    /** @return list<list<float>> an array per row */
    public function toArray(): array
    {
        $out = [];
        for ($i = 0; $i < $this->rows; $i++) {
            $out[] = $this->row($i);
        }
        return $out;
    }

    /** The numbers column by column, 8 bytes each, as the machine has them. */
    public function bytes(): string
    {
        return $this->bytes;
    }

    private function check(int $at, int $size, string $what): void
    {
        if ($at < 0 || $at >= $size) {
            throw new \OutOfRangeException("there is no $what $at");
        }
    }
}
