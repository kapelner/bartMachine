<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** Puts a DataTable together column by column. */
final class DataTableBuilder
{
    private array $columns = [];
    private ?int $rows = null;

    /** @internal */
    public function __construct()
    {
    }

    /**
     * Adds a column of numbers.
     *
     * @param array<int|float|null> $values null and NAN are missing values
     */
    public function numbers(string $name, array $values): self
    {
        $this->check($name, count($values));
        $this->columns[] = ['name' => $name, 'numbers' => Native::doubles(array_values($values)), 'codes' => null, 'levels' => []];
        return $this;
    }

    /**
     * Adds a factor.
     *
     * @param array<?string> $values null is a missing value
     * @param ?array<string> $levels the levels, in any order, of which some may not occur; null: the different values
     */
    public function factor(string $name, array $values, ?array $levels = null): self
    {
        $this->check($name, count($values));
        $known = [];
        foreach ($levels ?? $values as $level) {
            if ($level !== null) {
                $known[Native::text($level, "a level of the factor \"$name\"")] = true;
            }
        }
        // the keys of an array are numbers where they look like them
        $sorted = array_map(strval(...), array_keys($known));
        usort($sorted, strcmp(...));
        $code = array_flip($sorted);
        $codes = [];
        foreach ($values as $v) {
            if ($v !== null && (!is_string($v) || !isset($code[$v]))) {
                throw new \InvalidArgumentException((is_string($v) ? "\"$v\"" : get_debug_type($v)) . " is not a level of the factor \"$name\"");
            }
            $codes[] = $v === null ? -1 : $code[$v];
        }
        $this->columns[] = ['name' => $name, 'numbers' => null, 'codes' => Native::ints($codes), 'levels' => $sorted];
        return $this;
    }

    public function build(): DataTable
    {
        return DataTable::of($this->rows ?? 0, $this->columns);
    }

    private function check(string $name, int $length): void
    {
        Native::text($name, 'the name of a column');
        if ($length === 0) {
            throw new \InvalidArgumentException('the data are empty');
        }
        if ($this->rows !== null && $this->rows !== $length) {
            throw new \InvalidArgumentException("column \"$name\" has $length values, the others have {$this->rows}");
        }
        if (in_array($name, array_column($this->columns, 'name'), true)) {
            throw new \InvalidArgumentException("there are two columns \"$name\"");
        }
        $this->rows = $length;
    }
}
