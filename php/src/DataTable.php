<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * Predictors: columns of numbers and factors, with names. It is immutable and holds copies of what it is given.
 *
 * New data for a model need its training columns, found by name, in any order; other columns are ignored. The levels of a factor are sorted by
 * their bytes (as strcmp() does). New data need not have all levels of the training data. A level that the training data did not have is none of
 * theirs; that is not the same as a missing value. null and NAN are missing values.
 */
final class DataTable
{
    /**
     * @param list<array{name: string, numbers: ?CData, codes: ?CData, levels: list<string>}> $columns
     */
    private function __construct(public readonly int $rows, private readonly array $columns)
    {
    }

    /**
     * A table from columns by name. A column whose values are all int, float or null is one of numbers; one whose values are all string or null
     * is a factor. For other cases use builder().
     *
     * @param array<string, array<int|float|string|null>> $columns
     */
    public static function fromColumns(array $columns): self
    {
        $builder = self::builder();
        foreach ($columns as $name => $values) {
            $numbers = $texts = 0;
            foreach ($values as $v) {
                $numbers += is_int($v) || is_float($v) ? 1 : 0;
                $texts += is_string($v) ? 1 : 0;
            }
            if ($texts > 0 && $numbers > 0) {
                throw new \InvalidArgumentException("column \"$name\" has both numbers and texts");
            }
            $texts > 0 ? $builder->factor((string) $name, $values) : $builder->numbers((string) $name, $values);
        }
        return $builder->build();
    }

    /**
     * A table from rows, each an array by the names of the columns, as a database gives them.
     *
     * @param list<array<string, int|float|string|null>> $rows
     */
    public static function fromRows(array $rows): self
    {
        if ($rows === []) {
            throw new \InvalidArgumentException('the data are empty');
        }
        $columns = [];
        foreach (array_keys($rows[array_key_first($rows)]) as $name) {
            $columns[$name] = [];
        }
        foreach ($rows as $i => $row) {
            if (count($row) !== count($columns)) {
                throw new \InvalidArgumentException("row $i does not have the columns of the first row");
            }
            foreach ($columns as $name => $_) {
                if (!array_key_exists($name, $row)) {
                    throw new \InvalidArgumentException("row $i has no \"$name\"");
                }
                $columns[$name][] = $row[$name];
            }
        }
        return self::fromColumns($columns);
    }

    public static function builder(): DataTableBuilder
    {
        return new DataTableBuilder();
    }

    /**
     * @param list<array{name: string, numbers: ?CData, codes: ?CData, levels: list<string>}> $columns
     * @internal
     */
    public static function of(int $rows, array $columns): self
    {
        if ($rows < 1 || $columns === []) {
            throw new \InvalidArgumentException('the data are empty');
        }
        return new self($rows, $columns);
    }

    /** @return list<string> the names of the columns, in order */
    public function names(): array
    {
        return array_column($this->columns, 'name');
    }

    /** @internal */
    public function indexOf(string $name): int
    {
        $at = array_search($name, $this->names(), true);
        if ($at === false) {
            throw new \InvalidArgumentException("the data have no column \"$name\"");
        }
        return $at;
    }

    /**
     * Makes the engine's table for the time of a call.
     *
     * @param callable(CData): void $use
     * @internal
     */
    public function use(callable $use): void
    {
        $ffi = Library::ffi();
        $table = $ffi->bart_table_new($this->rows);
        if ($table === null) {
            throw new BartException((string) $ffi->bart_last_error());
        }
        try {
            foreach ($this->columns as $c) {
                if ($c['numbers'] !== null) {
                    Native::check($ffi->bart_table_add_numbers($table, $c['name'], $c['numbers']));
                    continue;
                }
                [$levels, $texts] = self::texts($c['levels']);
                Native::check($ffi->bart_table_add_factor($table, $c['name'], $c['codes'], $levels, count($c['levels'])));
                unset($texts); // the engine has copied them
            }
            $use($table);
        } finally {
            $ffi->bart_table_free($table);
        }
    }

    /**
     * Texts as C wants them.
     *
     * @param list<string> $texts
     * @return array{CData, list<CData>} a const char*[], and the memory of the texts, which must be kept as long as the array is used
     * @internal
     */
    public static function texts(array $texts): array
    {
        $ffi = Library::ffi();
        $array = $ffi->new('const char*[' . max(1, count($texts)) . ']');
        $memory = [];
        foreach (array_values($texts) as $i => $text) {
            $copy = $ffi->new('char[' . (strlen($text) + 1) . ']');
            if ($text !== '') {
                FFI::memcpy($copy, $text, strlen($text));
            }
            $memory[] = $copy;
            $array[$i] = $ffi->cast('const char*', FFI::addr($copy));
        }
        return [$array, $memory];
    }
}
