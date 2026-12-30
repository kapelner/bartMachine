<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/**
 * The result of Bart::bartMachineCV() and Bart::bartMachineExtendedCV(), R's bartMachineCV(): the model of all rows with the best setting, and what the cross-validation found.
 */
final class CvFit
{
    /**
     * @param Model|MulticlassModel|ExtendedModel $model the model, one like any other; an ExtendedModel if it is of an ordinal response or of log(y), or if the chosen
     *     setting is heteroskedastic
     * @param Results $cvStats the settings tried, the chosen one first and the others in the order of their errors (R's cv_stats), an array per
     *     column: k, nu, q, num_trees, oos_error, percent_diff (from the lowest error; for "log_density", whose errors can have any sign, that of their
     *     exponentials), alpha, num_cuts (NAN: the values of the data) and share (of the length of the chains that the error is from; only settings with 1 are chosen), and with
     *     two values of sampleKCvs, sparseCvs or heteroskedasticCvs also sample_k, sparse or heteroskedastic (1 or 0). Of a MulticlassModel: k, num_trees, alpha,
     *     brier_score, log_loss, misclassification_error, oos_error, percent_diff
     * @param list<int> $folds the fold of every row, from 0
     * @param ?Results $cvTrials what a search tried, in its order (R's cv_trials): k, nu, q, alpha, num_trees, share, oos_error, round (the first
     *     is 1) and num_cuts; null for a grid
     */
    public function __construct(
        public readonly Model|MulticlassModel|ExtendedModel $model,
        public readonly Results $cvStats,
        public readonly array $folds,
        public readonly ?Results $cvTrials,
    ) {
    }

    /** @internal */
    public static function of(Model|MulticlassModel|ExtendedModel $model, Results $all): self
    {
        $trials = $all->renamed(static fn (string $name): ?string => str_starts_with($name, 'trial_') ? substr($name, 6) : null);
        $stats = $all->renamed(static fn (string $name): ?string => str_starts_with($name, 'trial_') || $name === 'folds' ? null : $name);
        return new self($model, $stats, $all->shifted(-1, 'folds')->integers('folds'), count($trials) === 0 ? null : $trials);
    }
}
