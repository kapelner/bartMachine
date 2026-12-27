<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * The held-out errors of summary() and summaryValues() with newData and newY, R's summary(new_data = , new_y = ).
 *
 * @internal
 */
final class HeldOut
{
    private function __construct(public readonly Results $errors, public readonly string $text)
    {
    }

    /**
     * @param string $summary the text of the summary without them
     * @param ?list<string> $classes the place of each is its code; null: a regression
     * @param bool $integers whether the engine takes the codes as integers
     * @param callable(CData, CData, CData): int $call gets the table, the responses and where the results go
     * @return ?self null without test data
     */
    public static function of(?DataTable $newData, ?array $newY, string $summary, ?array $classes, bool $integers, callable $call): ?self
    {
        if ($newData === null && $newY === null) {
            return null;
        }
        if ($newData === null || $newY === null) {
            throw new \InvalidArgumentException('The held-out error needs both newData and newY.');
        }
        if (count($newY) !== $newData->rows) {
            throw new \InvalidArgumentException('newY has ' . count($newY) . " values, the data {$newData->rows} rows");
        }
        $codes = $classes === null ? array_values($newY)
            : array_map(static fn (string $name): int => (int) array_search($name, $classes, true), Response::knownNames($newY, $classes));
        $y = $integers ? Native::ints($codes) : Native::doubles($codes);
        $out = Library::ffi()->new('bart_results*');
        $newData->use(static fn (CData $table) => Native::check($call($table, $y, FFI::addr($out))));
        try {
            $text = Native::textOf(static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_summary_with_held_out($summary, $out, $buffer, $size));
        } finally {
            $errors = new Results($out);
        }
        return new self($errors, $text);
    }
}
