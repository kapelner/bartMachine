<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * R's bart_machine_convergence_diagnostics() of a model (Model::bartMachineConvergenceDiagnostics(), MulticlassModel::bartMachineConvergenceDiagnostics(), ExtendedModel::bartMachineConvergenceDiagnostics()): R-hat (rank-normalised split), the bulk and tail
 * effective sample sizes and the Geweke z-scores of sigma^2 (regression), k (if sampled), the number of leaves and f(x) at training rows, with
 * R's print() of them. echo prints the text.
 */
final class ConvergenceDiagnostics implements \Stringable
{
    /**
     * @param Results $values the numbers, named as at bart_convergence_diagnostics() in bindings/c/bart.h: a value per quantity (quantity, row,
     *     rhat, ess_bulk, ess_tail, flag, geweke_z_max, geweke_flag, geweke_z) and the summaries max_rhat, converged, num_chains, ... As every
     *     index of this package, row, rows and chains_f count from 0 (row is NAN for a quantity that is not f(x)).
     * @param string $text R's printed text, line for line, which numbers rows from 1 as R does
     */
    public function __construct(public readonly Results $values, public readonly string $text)
    {
    }

    /**
     * @param ?list<int> $rows
     * @param callable(?CData, int, ?CData, CData): int $diagnose gets the training table, the number of rows, the rows and where the results go
     * @param callable(CData, ?CData, CData): int $print gets the results, the buffer and the address of its size
     * @internal
     */
    public static function of(?DataTable $training, int $numRows, ?array $rows, callable $diagnose, callable $print): self
    {
        // rows from 0 here, from 1 in the engine (as R's)
        $at = $rows === null ? null : Native::ints(array_map(static fn (int $i): int => $i + 1, array_values($rows)));
        $count = $training === null ? 0 : ($rows === null ? $numRows : count($rows));
        $out = Library::ffi()->new('bart_results*');
        $run = static fn (?CData $table) => Native::check($diagnose($table, $count, $at, FFI::addr($out)));
        $training === null ? $run(null) : $training->use($run);
        try {
            $text = Native::textOf(static fn (?CData $buffer, CData $size): int => $print($out, $buffer, $size));
        } finally {
            $values = new Results($out);
        }
        return new self($values->shifted(-1, 'row', 'rows', 'chains_f'), $text);
    }

    /** Whether every R-hat is at most the threshold (R's converged); false when no R-hat could be computed. */
    public function converged(): bool
    {
        return $this->values->values('converged') === [1.0];
    }

    public function __toString(): string
    {
        return $this->text;
    }
}
