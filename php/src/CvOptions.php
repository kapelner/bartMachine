<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * The settings of Bart::bartMachineCV(), R's arguments of bartMachineCV() besides those of the model: `new CvOptions(kCvs: [2, 3], kFolds: 10)`. What is not
 * given (null) has the engine's default, which is R's. The engine checks them.
 */
final class CvOptions
{
    /** The errors that a choice among classification models can minimize; for regression it is always the RMSE */
    public const LOSSES = ['brier', 'log', 'misclassification', 'rps'];
    /** The ways to find the settings: every combination of the values, or a search between the smallest and the largest of them */
    public const SEARCHES = ['grid', 'random', 'halving', 'bayesopt'];

    /** The number of random folds */
    public readonly int $kFolds;
    /** "brier", "log" or "misclassification", or "rps", the ranked probability score, of an ordinal response, whose default it is */
    public readonly string $lossFunction;
    private readonly bool $lossGiven;
    /** The probability above which the positive class is predicted, for the misclassification error */
    public readonly float $probRuleClass;
    /** "grid", "random", "halving" (successive halving) or "bayesopt" (Bayesian optimization) */
    public readonly string $search;
    /** The work of a search, in settings; 0 for the size of the grid that the values make */
    public readonly int $searchBudget;
    /** The share of the burn-in and of the samples that the folds' models have */
    public readonly float $cvChainShare;
    /** Whether settings that differ in nu and q only share their models where that is accurate */
    public readonly bool $shareModels;

    /**
     * @param ?list<int> $numTreesCvs the numbers of trees; null: 50 and 200
     * @param ?list<int|float> $kCvs the values of k; null: 2, 3 and 5 for regression and 0.5, 1 and 2 for classification (1, 2 and 3.5 for logit), or only 2 if k is drawn
     * @param ?list<array{int|float, int|float}> $nuQCvs the pairs of nu and q; null: [3, 0.9], [3, 0.99] and [10, 0.75]. Regression only
     * @param ?list<int|float> $alphaCvs the values of alpha; null: that of the Options
     * @param ?list<int> $numCutsCvs the numbers of split points per feature, 0 for the values of the data (R's NULL); null: that of the Options
     * @param ?list<bool> $sampleKCvs [false, true] compares a k that is drawn with the trees with the fixed values of k: one more setting for each combination of the
     *     others; null: that of the Options. Not for a MulticlassModel; nor is $sparseCvs
     * @param ?list<bool> $sparseCvs [true, false] compares models with and without the sparse prior, twice the grid; null: that of the Options
     * @param ?int $kFolds the number of random folds, which follow from the seed (5); ignored with $foldsVec
     * @param ?list<int> $foldsVec the fold of every row, from 0 to the number of folds - 1
     */
    public function __construct(
        public readonly ?array $numTreesCvs = null,
        public readonly ?array $kCvs = null,
        public readonly ?array $nuQCvs = null,
        public readonly ?array $alphaCvs = null,
        public readonly ?array $numCutsCvs = null,
        ?int $kFolds = null,
        public readonly ?array $foldsVec = null,
        ?string $lossFunction = null,
        ?float $probRuleClass = null,
        ?string $search = null,
        ?int $searchBudget = null,
        ?float $cvChainShare = null,
        ?bool $shareModels = null,
        public readonly ?array $sampleKCvs = null,
        public readonly ?array $sparseCvs = null,
    ) {
        foreach ($nuQCvs ?? [] as $pair) {
            if (!is_array($pair) || count($pair) !== 2) {
                throw new \InvalidArgumentException('nuQCvs must be pairs of nu and q');
            }
        }
        $d = self::defaults();
        $this->kFolds = $kFolds ?? $d->num_folds;
        $this->lossGiven = $lossFunction !== null;
        $this->lossFunction = $lossFunction ?? self::LOSSES[$d->loss];
        self::lossCode($this->lossFunction);
        $this->probRuleClass = $probRuleClass ?? $d->prob_rule;
        $this->search = $search ?? self::SEARCHES[$d->search];
        if (!in_array($this->search, self::SEARCHES, true)) {
            throw new \InvalidArgumentException('search must be "grid", "random", "halving" or "bayesopt"');
        }
        $this->searchBudget = $searchBudget ?? $d->search_budget;
        $this->cvChainShare = $cvChainShare ?? $d->cv_chain_share;
        $this->shareModels = $shareModels ?? $d->share_models !== 0;
    }

    /** @internal */
    public static function lossCode(string $lossFunction): int
    {
        $at = array_search($lossFunction, self::LOSSES, true);
        return $at === false ? throw new \InvalidArgumentException('lossFunction must be "brier", "log", "misclassification" or, for an ordinal response, "rps"') : $at;
    }

    private static function defaults(): CData
    {
        $ffi = Library::ffi();
        $cv = $ffi->new('bart_cv_options');
        $ffi->bart_cv_options_default(FFI::addr($cv), FFI::sizeof($cv));
        return $cv;
    }

    /**
     * The struct for a call with data of this many rows.
     *
     * @param string $defaultLoss that of the kind of response, if no loss was given
     * @return array{CData, list<CData>} the bart_cv_options, and the arrays it points to, which must be kept as long as it is used
     * @internal
     */
    public function forCall(int $rows, string $defaultLoss = 'brier'): array
    {
        $ffi = Library::ffi();
        $cv = self::defaults();
        $keep = [];
        $set = static function (string $member, string $count, ?array $values, bool $integers) use ($ffi, $cv, &$keep): void {
            if ($values !== null) {
                $keep[] = $array = $integers ? Native::ints(array_values($values)) : Native::doubles(array_values($values));
                $cv->$member = $ffi->cast($integers ? 'const int32_t*' : 'const double*', FFI::addr($array));
                $cv->$count = count($values);
            }
        };
        $set('num_trees_cvs', 'num_num_trees_cvs', $this->numTreesCvs, true);
        $set('k_cvs', 'num_k_cvs', $this->kCvs, false);
        $pairs = $this->nuQCvs === null ? null : array_map(array_values(...), $this->nuQCvs);
        $set('nu_cvs', 'num_nu_q_cvs', $pairs === null ? null : array_column($pairs, 0), false);
        $set('q_cvs', 'num_nu_q_cvs', $pairs === null ? null : array_column($pairs, 1), false);
        $set('alpha_cvs', 'num_alpha_cvs', $this->alphaCvs, false);
        $set('num_cuts_cvs', 'num_num_cuts_cvs', $this->numCutsCvs, true);
        $flags = static fn (?array $values): ?array => $values === null ? null : array_map(static fn (bool $v): int => (int) $v, $values);
        $set('sample_k_cvs', 'num_sample_k_cvs', $flags($this->sampleKCvs), true);
        $set('sparse_cvs', 'num_sparse_cvs', $flags($this->sparseCvs), true);
        $cv->num_folds = $this->kFolds;
        if ($this->foldsVec !== null) {
            [$fold, $cv->num_folds] = Native::folds($this->foldsVec, $rows);
            $keep[] = $fold;
            $cv->folds = $ffi->cast('const int32_t*', FFI::addr($fold));
        }
        $cv->loss = self::lossCode($this->lossGiven ? $this->lossFunction : $defaultLoss);
        $cv->prob_rule = $this->probRuleClass;
        $cv->search = array_search($this->search, self::SEARCHES, true);
        $cv->search_budget = $this->searchBudget;
        $cv->cv_chain_share = $this->cvChainShare;
        $cv->share_models = (int) $this->shareModels;
        return [$cv, $keep];
    }
}
