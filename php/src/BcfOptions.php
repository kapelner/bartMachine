<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * The settings of a BcfModel besides those of its prognostic forest (BcfModel::defaultOptions()): `new BcfOptions(numEffectTrees: 30)`. What is not given (null)
 * has the engine's default, which the properties then show.
 */
final class BcfOptions
{
    /** The number of trees of the forest of the effect */
    public readonly int $numEffectTrees;
    /** The probability that the root of a tree of the effect is split, in the prior */
    public readonly float $effectAlpha;
    /** How fast that probability falls with depth */
    public readonly float $effectBeta;
    /** How strongly the values of the leaves of the effect are shrunk */
    public readonly float $effectK;
    /** "sd" or "chisq": the rule that flags units without overlap */
    public readonly string $overlapRule;
    /** The cutoff of the rule; null for that of the rule */
    public readonly ?float $overlapCut;
    /** Whether the flagged units are left out of the average effects */
    public readonly bool $excludeFlagged;
    /** The probability of the intervals of the average effects */
    public readonly float $confLevel;
    /**
     * Whether missing values of a covariate are imputed: each covariate that has some is predicted from the other covariates by a model of the rows that have it, as that of
     * Bart::bartMachine(), a number by its posterior mean and a factor by its most probable level; never from the treatment or the response, which would bias the effects. These models also
     * impute new data. The uncertainty of the imputed values is not part of that of the effects. They are in the model, not in its file: a model that was loaded needs new data without
     * missing values. false: missing values are an error.
     */
    public readonly bool $impute;

    /**
     * @param ?list<int|float> $propensity the probability of the treatment per row; null: estimated by a probit BART model of the treatment
     */
    public function __construct(
        ?int $numEffectTrees = null,
        ?float $effectAlpha = null,
        ?float $effectBeta = null,
        ?float $effectK = null,
        public readonly ?array $propensity = null,
        ?string $overlapRule = null,
        ?float $overlapCut = null,
        ?bool $excludeFlagged = null,
        ?float $confLevel = null,
        ?bool $impute = null,
    ) {
        [, $d] = self::defaults();
        $this->numEffectTrees = $numEffectTrees ?? $d->num_effect_trees;
        $this->effectAlpha = $effectAlpha ?? $d->effect_alpha;
        $this->effectBeta = $effectBeta ?? $d->effect_beta;
        $this->effectK = $effectK ?? $d->effect_k;
        $this->overlapRule = $overlapRule ?? ($d->overlap_chisq !== 0 ? 'chisq' : 'sd');
        if ($this->overlapRule !== 'sd' && $this->overlapRule !== 'chisq') {
            throw new \InvalidArgumentException('overlapRule must be "sd" or "chisq"');
        }
        $this->overlapCut = $overlapCut ?? (is_nan($d->overlap_cut) ? null : $d->overlap_cut);
        $this->excludeFlagged = $excludeFlagged ?? $d->exclude_flagged !== 0;
        $this->confLevel = $confLevel ?? $d->conf_level;
        $this->impute = $impute ?? $d->impute !== 0;
    }

    /**
     * @return array{CData, CData} the bart_options of the prognostic forest and the bart_bcf_options
     * @internal
     */
    public static function defaults(): array
    {
        $ffi = Library::ffi();
        $o = $ffi->new('bart_options');
        $b = $ffi->new('bart_bcf_options');
        $ffi->bart_bcf_options_default(FFI::addr($o), FFI::sizeof($o), FFI::addr($b), FFI::sizeof($b));
        return [$o, $b];
    }

    /**
     * The struct for a call with data of this many rows.
     *
     * @return array{CData, ?CData} the bart_bcf_options, and the scores it points to, which must be kept as long as it is used
     * @internal
     */
    public function forCall(int $rows): array
    {
        [, $b] = self::defaults();
        $scores = self::scores($this->propensity, $rows);
        if ($scores !== null) {
            $b->propensity_scores = Library::ffi()->cast('const double*', FFI::addr($scores));
        }
        $b->num_effect_trees = $this->numEffectTrees;
        $b->effect_alpha = $this->effectAlpha;
        $b->effect_beta = $this->effectBeta;
        $b->effect_k = $this->effectK;
        $b->overlap_chisq = $this->overlapRule === 'chisq' ? 1 : 0;
        $b->overlap_cut = $this->overlapCut ?? NAN;
        $b->exclude_flagged = (int) $this->excludeFlagged;
        $b->conf_level = $this->confLevel;
        $b->impute = (int) $this->impute;
        return [$b, $scores];
    }

    /**
     * @param ?array<int|float> $scores
     * @internal
     */
    public static function scores(?array $scores, int $rows): ?CData
    {
        if ($scores !== null && count($scores) !== $rows) {
            throw new \InvalidArgumentException('there are ' . count($scores) . " propensity scores, the covariates have $rows rows");
        }
        return $scores === null ? null : Native::doubles(array_values($scores));
    }
}
