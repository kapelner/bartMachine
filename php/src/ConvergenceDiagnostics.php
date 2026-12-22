<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/**
 * R's bart_machine_convergence_diagnostics() of a model (Model::convergenceDiagnostics()): R-hat (rank-normalised split), the bulk and tail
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
