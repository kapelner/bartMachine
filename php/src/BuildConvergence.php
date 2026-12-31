<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The convergence of the draws of a BartMachineBuild after the burn-in so far, the same number from every chain: the list convergence of R's bart_machine_progress(). */
final class BuildConvergence
{
    /**
     * @param array{quantity: list<string>, rhat: list<float>, ess_bulk: list<float>, ess_tail: list<float>} $diagnostics a list per column: of "f(x)", the largest R-hat and the
     *     smallest effective sizes of $numRows training rows, and, if the model has a single one, of "sigma^2"; NAN where a number is not known
     * @param int $numDrawsPerChain the draws of each of the chains
     * @param int $every if more than 1, only 1 of every so many of these draws was used
     * @param ?string $reason why there are no numbers; null if there are
     */
    public function __construct(
        public readonly array $diagnostics,
        public readonly int $numRows,
        public readonly int $numChains,
        public readonly int $numDrawsPerChain,
        public readonly int $every,
        public readonly ?string $reason,
    ) {
    }

    /**
     * @param array<string, list<string>> $texts
     * @internal
     */
    public static function of(Results $results, array $texts): self
    {
        $diagnostics = ['quantity' => $texts['convergence_quantity']];
        foreach (['rhat', 'ess_bulk', 'ess_tail'] as $name) {
            $diagnostics[$name] = $results->values("convergence_$name");
        }
        $number = static fn (string $name): int => (int) $results->scalar("convergence_$name");
        $reason = $texts['convergence_reason'][0] ?? '';
        return new self($diagnostics, $number('num_rows'), $number('num_chains'), $number('num_draws_per_chain'), $number('every'), $reason === '' ? null : $reason);
    }
}
